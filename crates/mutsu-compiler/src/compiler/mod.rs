use crate::value::HostValueExt;
use crate::value::LiteralValueExt;
use std::collections::{HashMap, HashSet};

use crate::ast::{ArgSupply, AssignOp, CallArg, Expr, PhaserKind, Stmt, make_anon_sub};
use crate::opcode::{
    CodeVarStore, CompiledCode, CompiledFns, CompiledFunction, DeclReset, OpCode, WhenMatcherKind,
};
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;
use crate::value::Value;
use crate::value::ValueMap;

/// §1.4 shadow-slot activation gate.
///
/// When active, [`Compiler::declare_local`] gives a shadowing inner-block `my $x`
/// its **own** fresh local slot (instead of sharing the outer `$x`'s slot) and
/// [`Compiler::pop_local_scope`] restores the outer binding in `local_map` on
/// scope exit, so shadowing correctness no longer relies on the runtime
/// `BlockScope` whole-`locals` restore.
///
/// **Default ON since 2026-07-12.** A fresh full toggle-ON whitelist survey
/// (1379 files) found **zero genuine regressions** — every file that fails ON
/// also fails OFF — confirming the §1.5 leaf-slot bakes (S1–S17) plus the
/// 2026-07-10 container-identity/cell work drove the §1.3 class-1 (name-keyed
/// env dual-store) breakage to zero. `MUTSU_NO_SHADOW_SLOTS` is a temporary
/// opt-out escape hatch (reverts to the old shared-slot + env-restore behavior).
/// See docs/archive/lexical-scope-slot-campaign.md and docs/archive/analysis-2026-09.md §1.4.
#[inline]
pub fn shadow_slots_active() -> bool {
    use std::sync::OnceLock;
    static ACTIVE: OnceLock<bool> = OnceLock::new();
    *ACTIVE.get_or_init(|| std::env::var_os("MUTSU_NO_SHADOW_SLOTS").is_none())
}

#[cfg(test)]
mod readonly_code_param_tests;

#[cfg(test)]
mod declaration_plan_tests {
    use super::Compiler;
    use crate::ast::Stmt;

    #[test]
    fn sub_declarations_leave_the_generic_statement_pool() {
        let (stmts, _) = crate::parse_dispatch::parse_source("sub f($x) { $x + 1 }; f(2)")
            .expect("source parses");
        let (code, compiled_fns) = Compiler::new().compile(&stmts);

        assert!(!code.sub_decl_plans.is_empty());
        let plan = code
            .sub_decl_plans
            .iter()
            .find(|plan| plan.name == crate::sym!("f") && !plan.compiled_routine_keys.is_empty())
            .expect("source-order f declaration plan");
        assert_eq!(plan.compiled_routine_keys.len(), 1);
        assert!(compiled_fns.contains_key(&plan.compiled_routine_keys[0]));
        assert!(
            code.stmt_pool
                .iter()
                .all(|stmt| !matches!(stmt, crate::ast::Stmt::SubDecl { .. })),
            "compiled sub declarations must not remain executable generic statements"
        );
        assert!(code.ops.iter().any(|op| matches!(
            op,
            crate::opcode::OpCode::RegisterDecl(idx)
                if matches!(
                    code.decl_plans.get(*idx as usize),
                    Some(crate::opcode::CompiledDeclPlanRef::Sub(_))
                )
        )));
    }

    #[test]
    fn nested_compilation_units_remap_colliding_routine_plan_keys() {
        let source = r#"
            sub outer-a() { multi sub inner(Int $x) { 1 }; &inner }
            sub outer-b() { multi sub inner(Int $x) { 2 }; &inner }
        "#;
        let (stmts, _) = crate::parse_dispatch::parse_source(source).expect("source parses");
        let (_code, compiled_fns) = Compiler::new().compile(&stmts);

        let inner_keys: Vec<_> = compiled_fns
            .values()
            .flat_map(|function| function.code.sub_decl_plans.iter())
            .filter(|plan| {
                plan.name == crate::sym!("inner") && !plan.compiled_routine_keys.is_empty()
            })
            .map(|plan| plan.compiled_routine_keys[0])
            .collect();
        // Each `inner` is registered from two plans — the hoist pass's and the
        // source-order one — and both carry the same compiled routine, so the
        // two declarations account for four key-bearing plans.
        assert_eq!(inner_keys.len(), 4);
        let distinct: std::collections::HashSet<_> = inner_keys.iter().copied().collect();
        assert_eq!(distinct.len(), 2);
        for key in &distinct {
            assert!(compiled_fns.contains_key(key));
        }
    }

    #[test]
    fn type_declarations_leave_the_generic_statement_pool() {
        let (stmts, _) = crate::parse_dispatch::parse_source(
            "role R { method r { 1 } }; class C does R { method c { 2 } }; C.new.c",
        )
        .expect("source parses");
        let (code, _) = Compiler::new().compile(&stmts);

        assert!(!code.class_decl_plans.is_empty());
        assert!(!code.role_decl_plans.is_empty());
        assert!(code.stmt_pool.iter().all(|stmt| !matches!(
            stmt,
            crate::ast::Stmt::ClassDecl { .. } | crate::ast::Stmt::RoleDecl { .. }
        )));
        assert!(code.ops.iter().any(|op| matches!(
            op,
            crate::opcode::OpCode::RegisterDecl(idx)
                if matches!(
                    code.decl_plans.get(*idx as usize),
                    Some(crate::opcode::CompiledDeclPlanRef::Class(_))
                )
        )));
        assert!(code.ops.iter().any(|op| matches!(
            op,
            crate::opcode::OpCode::RegisterDecl(idx)
                if matches!(
                    code.decl_plans.get(*idx as usize),
                    Some(crate::opcode::CompiledDeclPlanRef::Role(_))
                )
        )));
    }

    /// ADR-0019 G2 (architectural guard): a `token`/`rule` declaration —
    /// whether at the top level (F7 slice 1) or inside a class body (F7
    /// slice 2) — never leaves an executable `Stmt::TokenDecl`/`RuleDecl`
    /// clone in the generic `stmt_pool`, mirroring the sub/class/proto
    /// guard tests above. The regex body itself stays an opaque payload on
    /// the typed plan (`CompiledTokenDeclPlan::raw_body`/`ClassBodyOp::TokenRule`'s
    /// own `raw_body`) — ADR-0009's accepted execution model, not something
    /// this guard checks.
    #[test]
    fn token_rule_declarations_leave_the_generic_statement_pool() {
        let (stmts, _) = crate::parse_dispatch::parse_source(
            "token top_level { \\d+ }; class A { rule in_class { \\d+ } }",
        )
        .expect("source parses");
        let (code, _) = Compiler::new().compile(&stmts);

        assert!(
            code.stmt_pool.iter().all(|stmt| !matches!(
                stmt,
                crate::ast::Stmt::TokenDecl { .. } | crate::ast::Stmt::RuleDecl { .. }
            )),
            "compiled token/rule declarations must not remain executable generic statements"
        );

        // Top-level: registers via RegisterDecl(CompiledDeclPlanRef::Token).
        assert!(!code.token_decl_plans.is_empty());
        assert!(
            code.token_decl_plans
                .iter()
                .any(|plan| plan.name == crate::sym!("top_level"))
        );
        assert!(code.ops.iter().any(|op| matches!(
            op,
            crate::opcode::OpCode::RegisterDecl(idx)
                if matches!(
                    code.decl_plans.get(*idx as usize),
                    Some(crate::opcode::CompiledDeclPlanRef::Token(_))
                )
        )));

        // Class body: registers via ClassBodyOp::TokenRule, not Other/chunk.
        let plan_a = code
            .class_decl_plans
            .iter()
            .find(|plan| plan.name == crate::sym!("A"))
            .expect("class A declaration plan");
        assert!(plan_a.body_plan.iter().any(|op| matches!(
            op,
            crate::opcode::ClassBodyOp::TokenRule { plan }
                if plan.name == crate::sym!("in_class")
        )));
    }

    /// ADR-0019 G2 (architectural guard, comprehensive sweep): one program
    /// declaring every migrated declaration kind at once — top-level `sub`,
    /// `proto sub`/`multi sub`, `token`, `rule`, `class`, and a class body's
    /// own nested `method`/`token`/`rule` — leaves NO declaration-shaped
    /// `Stmt` in `stmt_pool` (top level, nested compiled functions, or a
    /// class body's own `ClassBodyOp::Other`/`ClassSub` raw payload). The
    /// per-kind tests above each cover one declaration kind in isolation;
    /// this test exists because that isolation could hide a kind-vs-kind
    /// interaction (e.g. a nested declaration only regressing when a
    /// sibling kind is also present) that no single-kind test would catch.
    /// `stmt_pool` itself is not asserted empty — it also carries
    /// non-declaration payloads (`gather` bodies, closures) — only that it
    /// holds none of the six migrated declaration `Stmt` variants.
    ///
    /// A **role body** is deliberately NOT swept the same way: every
    /// `RoleBodyOp::Deferred` statement (not just `token`/`rule`) keeps a
    /// raw `Stmt` by design — a role's composing package is unknown until
    /// composition (ADR-0019 D8-1/D8-2), so `Deferred` is the accepted
    /// carve-out bucket for any deferred statement kind, not a regression
    /// surface this guard should police.
    #[test]
    fn every_migrated_declaration_kind_together_leaves_the_generic_statement_pool() {
        let (stmts, _) = crate::parse_dispatch::parse_source(
            "sub f($x) { $x };
             proto sub p($x) {*}; multi sub p(Int $x) { $x };
             token t1 { \\d+ };
             rule r1 { \\d+ };
             class C {
                 method cm { 2 }
                 token ct { 'y' }
                 rule cr { 'z' }
             }",
        )
        .expect("source parses");
        let (code, compiled_fns) = Compiler::new().compile(&stmts);

        let is_migrated_decl = |stmt: &Stmt| {
            matches!(
                stmt,
                Stmt::SubDecl { .. }
                    | Stmt::ProtoDecl { .. }
                    | Stmt::TokenDecl { .. }
                    | Stmt::RuleDecl { .. }
                    | Stmt::ClassDecl { .. }
                    | Stmt::RoleDecl { .. }
            )
        };
        assert!(
            code.stmt_pool.iter().all(|stmt| !is_migrated_decl(stmt)),
            "top-level stmt_pool: {:?}",
            code.stmt_pool
        );
        for function in compiled_fns.values() {
            assert!(
                function
                    .code
                    .stmt_pool
                    .iter()
                    .all(|stmt| !is_migrated_decl(stmt)),
                "nested compiled-function stmt_pool: {:?}",
                function.code.stmt_pool
            );
        }
        for plan in &code.class_decl_plans {
            for op in &plan.body_plan {
                if let crate::opcode::ClassBodyOp::Other { raw, .. }
                | crate::opcode::ClassBodyOp::ClassSub { raw, .. } = op
                {
                    assert!(
                        !is_migrated_decl(raw),
                        "class {} body op: {raw:?}",
                        plan.name
                    );
                }
            }
        }
    }

    /// ADR-0019 C8: a non-trivial proto body compiles its `{*}`-rewritten
    /// dispatch once, at declaration time, instead of leaving the VM to
    /// rewrite and OTF-compile the AST on every call.
    #[test]
    fn nontrivial_proto_declarations_compile_their_dispatch_body() {
        let (stmts, _) = crate::parse_dispatch::parse_source(
            "proto sub f($x) { say 'before'; {*} }; multi sub f(Int $x) { $x }; f(1)",
        )
        .expect("source parses");
        let (code, compiled_fns) = Compiler::new().compile(&stmts);

        assert!(!code.proto_decl_plans.is_empty());
        let plan = code
            .proto_decl_plans
            .iter()
            .find(|plan| plan.name == crate::sym!("f"))
            .expect("proto f declaration plan");
        let key = plan
            .compiled_routine_key
            .expect("non-trivial proto body must compile a routine");
        assert!(compiled_fns.contains_key(&key));
        assert!(
            code.stmt_pool
                .iter()
                .all(|stmt| !matches!(stmt, crate::ast::Stmt::ProtoDecl { .. })),
            "compiled proto declarations must not remain executable generic statements"
        );
        assert!(code.ops.iter().any(|op| matches!(
            op,
            crate::opcode::OpCode::RegisterDecl(idx)
                if matches!(
                    code.decl_plans.get(*idx as usize),
                    Some(crate::opcode::CompiledDeclPlanRef::Proto(_))
                )
        )));
    }

    /// A trivial proto (`{*}` only) dispatches implicitly and has no
    /// candidate body of its own to compile.
    #[test]
    fn trivial_proto_declarations_compile_no_dispatch_body() {
        let (stmts, _) =
            crate::parse_dispatch::parse_source("proto sub g($x) {*}; multi sub g(Int $x) { $x }")
                .expect("source parses");
        let (code, _) = Compiler::new().compile(&stmts);

        let plan = code
            .proto_decl_plans
            .iter()
            .find(|plan| plan.name == crate::sym!("g"))
            .expect("proto g declaration plan");
        assert!(plan.compiled_routine_key.is_none());
    }

    /// ADR-0019 C8 scoping (2026-08-17): a `proto method`/`proto submethod`
    /// NEVER compiles a dispatch body, even with a non-trivial body, unlike a
    /// package-level proto sub above. Giving a proto method's `{*}` body its
    /// own compiled routine is unbuilt capability (`run_proto_method` still
    /// tree-walks `CompiledProtoDeclPlan::legacy_body` for every proto
    /// method call) — this is the load-bearing fact behind that scoping
    /// note's "RETAIN `legacy_body`" conclusion. If this test ever needs to
    /// change, the scoping note's conclusion needs revisiting too.
    #[test]
    fn nontrivial_proto_method_declarations_compile_no_dispatch_body() {
        let (stmts, _) = crate::parse_dispatch::parse_source(
            "class C { proto method f($x) { say 'before'; {*} }; multi method f(Int $x) { $x } }",
        )
        .expect("source parses");
        let (code, _) = Compiler::new().compile(&stmts);

        let class_plan = code
            .class_decl_plans
            .iter()
            .find(|plan| plan.name == crate::sym!("C"))
            .expect("class C declaration plan");
        let chunk = class_plan
            .body_plan
            .iter()
            .find_map(|op| match op {
                crate::opcode::ClassBodyOp::ProtoMethod { chunk, .. } => chunk.as_ref(),
                _ => None,
            })
            .expect("proto method f compiled as a ClassBodyOp::ProtoMethod chunk");
        let plan = chunk
            .code
            .proto_decl_plans
            .iter()
            .find(|plan| plan.name == crate::sym!("f") && plan.is_method)
            .expect("proto method f declaration plan");
        assert!(
            plan.compiled_routine_key.is_none(),
            "a proto method never compiles its own dispatch body, trivial or not"
        );
    }

    /// ADR-0019 D1: a class declaration's stub-ness and `trusts` targets are
    /// precomputed at plan lowering, so registration never re-walks the body
    /// to judge them (`check_class_role_redeclaration`, `publish_class_shell`).
    #[test]
    fn class_declarations_precompute_stub_and_trusts() {
        let (stmts, _) = crate::parse_dispatch::parse_source(
            "class A { trusts B; has $.x }; class B { }; class Stub { ... }",
        )
        .expect("source parses");
        let (code, _) = Compiler::new().compile(&stmts);

        let plan_a = code
            .class_decl_plans
            .iter()
            .find(|plan| plan.name == crate::sym!("A"))
            .expect("class A declaration plan");
        assert!(!plan_a.is_stub);
        assert_eq!(
            plan_a.trusts.iter().map(|s| s.as_str()).collect::<Vec<_>>(),
            vec!["B"]
        );

        let plan_stub = code
            .class_decl_plans
            .iter()
            .find(|plan| plan.name == crate::sym!("Stub"))
            .expect("class Stub declaration plan");
        assert!(plan_stub.is_stub);
        assert!(plan_stub.trusts.is_empty());
    }

    /// ADR-0019 D6-1: names a class body `my`/`state`-declares at its own
    /// top level are precomputed at plan lowering, so
    /// `persist_class_body_statics` never re-walks the raw body to derive
    /// them. `our`/`dynamic` declarations and non-`VarDecl` statements are
    /// excluded.
    #[test]
    fn class_declarations_precompute_declared_static_names() {
        let (stmts, _) = crate::parse_dispatch::parse_source(
            "class A { my $x = 1; state $y = 2; our $z = 3; has $.w }",
        )
        .expect("source parses");
        let (code, _) = Compiler::new().compile(&stmts);

        let plan_a = code
            .class_decl_plans
            .iter()
            .find(|plan| plan.name == crate::sym!("A"))
            .expect("class A declaration plan");
        let mut names: Vec<_> = plan_a
            .declared_static_names
            .iter()
            .map(|s| s.as_str())
            .collect();
        names.sort_unstable();
        assert_eq!(names, vec!["x", "y"]);
    }

    /// ADR-0019 D4-2: a bracketed `is`/`does` parent whose bracket content
    /// parsed as a clean expression list (D4-1) is precompiled into a
    /// declaration-trait-arg chunk per argument, keyed by the same
    /// concatenated parent string `parents`/`does_parents` use. A literal
    /// argument stays a `Literal` with no chunk; a non-literal argument
    /// (here, a variable reference) compiles to a `Compiled` chunk.
    #[test]
    fn class_declarations_precompute_parent_arg_chunks() {
        let (stmts, _) =
            crate::parse_dispatch::parse_source("class A is Bar[Int, $x] does Baz[42] { }")
                .expect("source parses");
        let (code, _) = Compiler::new().compile(&stmts);

        let plan_a = code
            .class_decl_plans
            .iter()
            .find(|plan| plan.name == crate::sym!("A"))
            .expect("class A declaration plan");
        let mut keys: Vec<_> = plan_a
            .parent_arg_chunks
            .iter()
            .map(|(key, _)| key.as_str())
            .collect();
        keys.sort_unstable();
        assert_eq!(keys, vec!["Bar[Int, $x]", "Baz[42]"]);

        let (_, bar_args) = plan_a
            .parent_arg_chunks
            .iter()
            .find(|(key, _)| key == "Bar[Int, $x]")
            .expect("Bar[Int, $x] chunk entry");
        assert_eq!(bar_args.len(), 2);
        assert!(matches!(
            bar_args[1],
            crate::opcode::DeclTraitArg::Compiled(_)
        ));

        let (_, baz_args) = plan_a
            .parent_arg_chunks
            .iter()
            .find(|(key, _)| key == "Baz[42]")
            .expect("Baz[42] chunk entry");
        assert_eq!(baz_args.len(), 1);
        let literal = baz_args[0].literal().expect("Baz[42] arg is a literal");
        assert!(matches!(literal.view(), crate::value::ValueView::Int(42)));
    }

    /// ADR-0019 D2a: a class declaration's own attribute names — including
    /// ones nested inside a body `sub`, and excluding class-level `our`/`my`
    /// attributes — are precomputed at plan lowering, so `run_class_body`
    /// never re-walks the body to derive them.
    #[test]
    fn class_declarations_precompute_own_attribute_names() {
        let (stmts, _) = crate::parse_dispatch::parse_source(
            "class A { has $.x; has $!y; our $.z; sub f { has $.w } }",
        )
        .expect("source parses");
        let (code, _) = Compiler::new().compile(&stmts);

        let plan_a = code
            .class_decl_plans
            .iter()
            .find(|plan| plan.name == crate::sym!("A"))
            .expect("class A declaration plan");
        let mut names: Vec<_> = plan_a
            .own_attribute_names
            .iter()
            .map(|s| s.as_str())
            .collect();
        names.sort_unstable();
        assert_eq!(names, vec!["w", "x", "y"]);
    }

    /// ADR-0019 D6-3a/b/c: `body_plan` mirrors `run_class_body`'s own
    /// flattened dispatch order one-op-per-statement (including the
    /// interstitial `Stmt::SetLine` markers the parser inserts, which
    /// classify as `Other` the same way `run_class_body`'s `_` arm treats
    /// them today), with a nested-sub `has` appended at the end (matching
    /// `own_attribute_names`'s own append order), classifies each statement
    /// kind into the right op, and compiles a standalone chunk for every
    /// arm that carries a raw statement (`Other`/`ClassSub` in D6-3b,
    /// `CodeAlias`/`ProtoMethod`/`LeavePhaser` in D6-3c).
    #[test]
    fn class_declarations_precompute_body_plan() {
        let (stmts, _) = crate::parse_dispatch::parse_source(
            r#"
            class A {
                has $.x;
                method m() { 42 }
                also does Baz;
                sub helper() { 1 }
                our &alias ::= &m;
                proto method p(|) {*}
                my $will-be-static will leave { 1 } = 1;
                sub f { has $.w }
                method g() { if True { has $.v } }
                our ($p, $q) := (1, 2);
            }
            "#,
        )
        .expect("source parses");
        let (code, _) = Compiler::new().compile(&stmts);

        let plan_a = code
            .class_decl_plans
            .iter()
            .find(|plan| plan.name == crate::sym!("A"))
            .expect("class A declaration plan");

        // Every `Other` op (the `SetLine` markers and the `my`-lexical
        // statement, matching `declared_static_names`'s own separate
        // handling of body statics) got its own compiled chunk (D6-3b).
        use crate::opcode::ClassBodyOp;
        for op in &plan_a.body_plan {
            if let ClassBodyOp::Other { chunk, .. } = op {
                assert!(chunk.is_some(), "Other op missing a compiled chunk: {op:?}");
            }
        }

        // Filtering out `Other` ops leaves exactly the typed arms, in
        // source order, with the nested-sub `has` appended at the tail.
        let typed: Vec<&ClassBodyOp> = plan_a
            .body_plan
            .iter()
            .filter(|op| !matches!(op, ClassBodyOp::Other { .. }))
            .collect();
        assert_eq!(typed.len(), 11, "typed ops: {typed:?}");
        assert!(matches!(
            typed[0],
            ClassBodyOp::Attr { name, .. } if *name == crate::sym!("x")
        ));
        assert!(matches!(typed[1], ClassBodyOp::Method));
        assert!(matches!(
            typed[2],
            ClassBodyOp::Does { name, .. } if *name == crate::sym!("Baz")
        ));
        // `ClassSub` shares `Other`'s chunk mechanism (D6-3b).
        assert!(matches!(
            typed[3],
            ClassBodyOp::ClassSub { name, chunk: Some(_), .. } if *name == crate::sym!("helper")
        ));
        // `CodeAlias`/`ProtoMethod`/`LeavePhaser` compile the same way (D6-3c).
        assert!(matches!(
            typed[4],
            ClassBodyOp::CodeAlias { chunk: Some(_), .. }
        ));
        assert!(matches!(
            typed[5],
            ClassBodyOp::ProtoMethod { chunk: Some(_), .. }
        ));
        // `my $will-be-static will leave { 1 } = 1` lowers to a
        // `SyntheticBlock` of [the `VarDecl` (an `Other` op), the `will
        // leave` trait's own `Phaser { kind: Leave, .. }` statement].
        assert!(matches!(
            typed[6],
            ClassBodyOp::LeavePhaser { chunk: Some(_), .. }
        ));
        // `sub f { has $.w }` is itself a `SubDecl` (another `ClassSub`). Its
        // nested `has $.w` comes ahead of it, as does that in a method's
        // control-flow block (#8441): the code that holds a `has` finds the
        // attribute there when it runs.
        assert!(matches!(
            typed[7],
            ClassBodyOp::Attr { name, .. } if *name == crate::sym!("w")
        ));
        assert!(matches!(
            typed[8],
            ClassBodyOp::ClassSub { name, chunk: Some(_), .. } if *name == crate::sym!("f")
        ));
        assert!(matches!(
            typed[9],
            ClassBodyOp::Attr { name, .. } if *name == crate::sym!("v")
        ));
        assert!(matches!(typed[10], ClassBodyOp::Method));
        // `our ($p, $q) := ...` nests its bind group inside the outer
        // destructuring `SyntheticBlock`: the outer one is looked through, the
        // bind group stays one `Other` op so it compiles with its context.
        let bind_groups = plan_a
            .body_plan
            .iter()
            .filter(|op| {
                matches!(
                    op,
                    ClassBodyOp::Other {
                        raw: Stmt::BindGroup(_),
                        ..
                    }
                )
            })
            .count();
        assert_eq!(bind_groups, 1);
        assert!(!plan_a.body_plan.iter().any(|op| matches!(
            op,
            ClassBodyOp::Other { raw: crate::ast::sequence!(_), .. }
                if !matches!(op, ClassBodyOp::Other { raw: Stmt::BindGroup(_), .. })
        )));
    }

    /// ADR-0019 F7 slice 2: `token`/`rule` declarations inside a class body
    /// classify into their own typed `ClassBodyOp::TokenRule` plan instead
    /// of falling into `Other`'s raw-`Stmt` fallback — they need no
    /// `CompiledDeclExpr` chunk (the regex body stays interpreter-executed
    /// per ADR-0009), but the registration shell (name/params/multi) is
    /// precomputed just like the top-level `RegisterDecl(Token)` path.
    #[test]
    fn class_declarations_body_plan_types_token_rule_declarations() {
        let (stmts, _) =
            crate::parse_dispatch::parse_source("class A { token t { a }; rule r { a } }")
                .expect("source parses");
        let (code, _) = Compiler::new().compile(&stmts);

        let plan_a = code
            .class_decl_plans
            .iter()
            .find(|plan| plan.name == crate::sym!("A"))
            .expect("class A declaration plan");

        use crate::opcode::ClassBodyOp;
        let token_rule_ops: Vec<&ClassBodyOp> = plan_a
            .body_plan
            .iter()
            .filter(|op| matches!(op, ClassBodyOp::TokenRule { .. }))
            .collect();
        assert_eq!(token_rule_ops.len(), 2, "ops: {token_rule_ops:?}");
        let names: Vec<String> = token_rule_ops
            .iter()
            .map(|op| {
                let ClassBodyOp::TokenRule { plan } = op else {
                    unreachable!()
                };
                plan.name.resolve()
            })
            .collect();
        assert_eq!(names, vec!["t".to_string(), "r".to_string()]);
        assert!(
            plan_a
                .body_plan
                .iter()
                .all(|op| !matches!(op, ClassBodyOp::Other { raw, .. }
                    if matches!(raw, Stmt::TokenDecl { .. } | Stmt::RuleDecl { .. })))
        );
    }

    /// ADR-0019 D6-3d: `ClassBodyOp::LeavePhaser`'s chunk must compile the
    /// phaser's own *inner* body, not the wrapping `Stmt::Phaser` statement
    /// — `compiler/stmt.rs`'s `Stmt::Phaser { .. } => {}` catch-all arm
    /// compiles a bare (un-lowered) `PhaserKind::Leave` statement to a
    /// no-op, since LEAVE is normally driven by the enclosing `BlockScope`
    /// registering a callback rather than by direct statement compilation.
    /// Compiling the wrapper directly (the pre-fix behavior) would silently
    /// produce a dead chunk with no observable side effect.
    #[test]
    fn class_declarations_leave_phaser_chunk_compiles_inner_body() {
        let (stmts, _) = crate::parse_dispatch::parse_source(
            "class A { my $will-be-static will leave { $tracker = 99 } = 1; }",
        )
        .expect("source parses");
        let (code, _) = Compiler::new().compile(&stmts);

        let plan_a = code
            .class_decl_plans
            .iter()
            .find(|plan| plan.name == crate::sym!("A"))
            .expect("class A declaration plan");

        use crate::opcode::ClassBodyOp;
        let phaser_chunk = plan_a
            .body_plan
            .iter()
            .find_map(|op| match op {
                ClassBodyOp::LeavePhaser { chunk: Some(c), .. } => Some(c),
                _ => None,
            })
            .expect("a compiled LeavePhaser chunk");
        // The wrapper-statement compile (the pre-fix behavior) emits no
        // opcodes for `$tracker = 99` at all; compiling the inner body
        // directly must emit real assignment bytecode.
        assert!(
            !phaser_chunk.code.ops.is_empty(),
            "LeavePhaser chunk must not be empty (compiled the no-op wrapper instead of the inner body)"
        );
        assert!(
            phaser_chunk
                .code
                .constants
                .iter()
                .any(|v| v.to_string_value() == "99"),
            "LeavePhaser chunk should embed the inner body's `99` literal, ops: {:?}",
            phaser_chunk.code.ops
        );
    }

    /// ADR-0019 D6-3d: an `Other` op's chunk must qualify a bare package
    /// variable against the *declaring class's own name*, not the outer
    /// (enclosing) compiler's ambient package — `t/strict-use-and-eval.t`'s
    /// `no strict; class Foo { $foo = 42; }` regressed under the
    /// `MUTSU_DROP_LEGACY_CLASS_BODY=1` instrument until this was fixed:
    /// `Compiler::qualify_variable_name` bakes package qualification in at
    /// COMPILE time, and a body-plan chunk compiled with the wrong ambient
    /// `current_package` silently wrote a bare (unqualified) global instead
    /// of `Foo::foo`, diverging from `run_block_raw`'s registration-time
    /// compile (which qualifies against the interpreter's
    /// `current_package()`, already switched to `Foo` by then).
    #[test]
    fn class_declarations_other_chunk_qualifies_against_declaring_class() {
        let (stmts, _) =
            crate::parse_dispatch::parse_source("class Foo { $foo = 42; }").expect("parses");
        let (code, _) = Compiler::new().compile(&stmts);

        let plan_foo = code
            .class_decl_plans
            .iter()
            .find(|plan| plan.name == crate::sym!("Foo"))
            .expect("class Foo declaration plan");

        // A `SetLine` marker statement (interstitial, parser-inserted) is
        // also classified as `Other` and compiles to an empty chunk, so
        // check every `Other` chunk rather than assuming the first is the
        // `$foo = 42;` assignment.
        use crate::opcode::ClassBodyOp;
        let other_chunks: Vec<_> = plan_foo
            .body_plan
            .iter()
            .filter_map(|op| match op {
                ClassBodyOp::Other { chunk: Some(c), .. } => Some(c),
                _ => None,
            })
            .collect();
        assert!(
            !other_chunks.is_empty(),
            "expected at least one Other chunk"
        );
        assert!(
            other_chunks.iter().any(|c| c
                .code
                .constants
                .iter()
                .any(|v| v.to_string_value() == "Foo::foo")),
            "an Other chunk should qualify `$foo` as `Foo::foo`, chunks' constants: {:?}",
            other_chunks
                .iter()
                .map(|c| &c.code.constants)
                .collect::<Vec<_>>()
        );
    }

    /// ADR-0019 D2a: a role declaration's own attribute names, `use`d module
    /// names, and body-declared type names are precomputed at plan lowering,
    /// so `walk_role_body`'s pre-scan pass never re-derives them.
    #[test]
    fn role_declarations_precompute_body_prescan() {
        let (stmts, _) = crate::parse_dispatch::parse_source(
            "role R { use JSON::Fast; has $.x; my class Inner { } }",
        )
        .expect("source parses");
        let (code, _) = Compiler::new().compile(&stmts);

        let plan_r = code
            .role_decl_plans
            .iter()
            .find(|plan| plan.name == crate::sym!("R"))
            .expect("role R declaration plan");
        assert_eq!(
            plan_r
                .own_attribute_names
                .iter()
                .map(|s| s.as_str())
                .collect::<Vec<_>>(),
            vec!["x"]
        );
        assert_eq!(plan_r.body_used_modules, vec!["JSON::Fast".to_string()]);
        assert_eq!(plan_r.body_declared_types, vec!["Inner".to_string()]);
    }

    /// ADR-0019 D7-1/D9-1: a role declaration's stub-ness and its first
    /// our-scope violation (if any) are precomputed at plan lowering, so
    /// `register_role_decl` never re-walks the raw body to derive them.
    #[test]
    fn role_declarations_precompute_stub_and_our_scope_violation() {
        let (stmts, _) =
            crate::parse_dispatch::parse_source("role Stub { ... }; role Plain { has $.x }")
                .expect("source parses");
        let (code, _) = Compiler::new().compile(&stmts);

        let plan_stub = code
            .role_decl_plans
            .iter()
            .find(|plan| plan.name == crate::sym!("Stub"))
            .expect("role Stub declaration plan");
        assert!(plan_stub.is_stub);
        assert_eq!(plan_stub.our_scope_violation.as_deref(), None);

        let plan_plain = code
            .role_decl_plans
            .iter()
            .find(|plan| plan.name == crate::sym!("Plain"))
            .expect("role Plain declaration plan");
        assert!(!plan_plain.is_stub);
        assert_eq!(plan_plain.our_scope_violation.as_deref(), None);

        let (stmts, _) =
            crate::parse_dispatch::parse_source("role R { our $x = 1 }").expect("source parses");
        let (code, _) = Compiler::new().compile(&stmts);
        let plan_r = code
            .role_decl_plans
            .iter()
            .find(|plan| plan.name == crate::sym!("R"))
            .expect("role R declaration plan");
        assert_eq!(plan_r.our_scope_violation.as_deref(), Some("variable"));

        let (stmts, _) =
            crate::parse_dispatch::parse_source("role R { class C {} }").expect("source parses");
        let (code, _) = Compiler::new().compile(&stmts);
        let plan_r = code
            .role_decl_plans
            .iter()
            .find(|plan| plan.name == crate::sym!("R"))
            .expect("role R declaration plan");
        assert_eq!(plan_r.our_scope_violation.as_deref(), Some("class"));

        // A `my class` inside a role is lexically scoped and allowed.
        let (stmts, _) =
            crate::parse_dispatch::parse_source("role R { my class C {} }").expect("source parses");
        let (code, _) = Compiler::new().compile(&stmts);
        let plan_r = code
            .role_decl_plans
            .iter()
            .find(|plan| plan.name == crate::sym!("R"))
            .expect("role R declaration plan");
        assert_eq!(plan_r.our_scope_violation.as_deref(), None);
    }

    /// ADR-0019 D7-4: a role's `body_plan` is an ordered, typed mirror of
    /// its body's scope members, one op per statement
    /// `walk_role_body`'s dispatch loop visits — the role-side twin of
    /// D6-3a's class `body_plan`.
    #[test]
    fn role_declarations_precompute_body_plan() {
        let (stmts, _) = crate::parse_dispatch::parse_source(
            r#"
            role R does Some {
                has $.x;
                method m { 42 }
                also does Baz;
                say "hi";
            }
            "#,
        )
        .expect("source parses");
        let (code, _) = Compiler::new().compile(&stmts);

        let plan_r = code
            .role_decl_plans
            .iter()
            .find(|plan| plan.name == crate::sym!("R"))
            .expect("role R declaration plan");

        // Filtering out `Deferred` ops (the `SetLine` markers and the `say`
        // statement) leaves exactly the typed arms, in source order. The
        // role-header `does Some` clause is a synthetic `DoesDecl`
        // prepended to the body, so it appears before the body-level
        // `does Baz` clause even though both classify as `Parent`.
        use crate::opcode::RoleBodyOp;
        let typed: Vec<&RoleBodyOp> = plan_r
            .body_plan
            .iter()
            .filter(|op| !matches!(op, RoleBodyOp::Deferred { .. }))
            .collect();
        assert_eq!(typed.len(), 4, "typed ops: {typed:?}");
        assert!(matches!(typed[0], RoleBodyOp::Parent));
        assert!(matches!(
            typed[1],
            RoleBodyOp::Attr { name, .. } if *name == crate::sym!("x")
        ));
        assert!(matches!(typed[2], RoleBodyOp::Method));
        assert!(matches!(typed[3], RoleBodyOp::Parent));
    }

    /// ADR-0019 D8-1/D8-2: each deferred (non-attribute, non-method,
    /// non-`does`) role-body statement gets its own precompiled
    /// `DeferredBodyOp`, one per `RoleBodyOp::Deferred` entry in
    /// `body_plan`. Only `TypeDecl` (a nested `class`/`role`, which always
    /// registers under the role's own package regardless of composition
    /// site) gets a compiled `chunk`; `TokenRule` (composing-class package
    /// unknown until composition) and `Plain` (the ambient package at the
    /// composition call site, also unknown until composition — see
    /// `compile_role_deferred_body`'s doc comment for the
    /// `my package G { class A is Array[T] {} }` case that ruled this out)
    /// both keep `chunk: None` and fall back to `raw`. A non-`our`/
    /// non-`dynamic` `VarDecl` records its own name in `declared_vars`.
    #[test]
    fn role_declarations_precompute_deferred_body() {
        let (stmts, _) = crate::parse_dispatch::parse_source(
            r#"
            role R {
                has $.x;
                method m { 42 }
                my $y = 1;
                token t { a }
                my class Inner { }
                say "hi";
            }
            "#,
        )
        .expect("source parses");
        let (code, _) = Compiler::new().compile(&stmts);

        let plan_r = code
            .role_decl_plans
            .iter()
            .find(|plan| plan.name == crate::sym!("R"))
            .expect("role R declaration plan");

        use crate::opcode::RoleBodyOp;
        // ADR-0019 D8-2: `deferred_body_ops` additionally filters out
        // `SetLine` markers (and the `__mutsu_stub_die`/`__mutsu_stub_warn`
        // stub markers) that `body_plan`'s `Deferred` catch-all still
        // matches — `walk_role_body`'s own runtime dispatch never defers
        // either, so keeping them out of `deferred_body_ops` is what makes
        // it empty for a method-only role body, matching runtime dispatch
        // (see `compile_role_deferred_body`'s doc comment). Count only the
        // "real" deferred statements here.
        let deferred_count = plan_r
            .body_plan
            .iter()
            .filter(|op| {
                matches!(
                    op,
                    RoleBodyOp::Deferred { raw, .. }
                        if !matches!(raw.as_ref(), Stmt::SetLine(..))
                )
            })
            .count();
        assert_eq!(plan_r.deferred_body_ops.len(), deferred_count);

        use crate::opcode::DeferredBodyOpKind;
        let var_op = plan_r
            .deferred_body_ops
            .iter()
            .find(|op| matches!(&op.raw, Stmt::VarDecl { name, .. } if name == "y"))
            .expect("the `my $y = 1` deferred op");
        assert_eq!(var_op.kind, DeferredBodyOpKind::Plain);
        assert!(var_op.chunk.is_some());
        assert_eq!(
            var_op
                .declared_vars
                .iter()
                .map(|s| s.as_str())
                .collect::<Vec<_>>(),
            vec!["y"]
        );

        let token_op = plan_r
            .deferred_body_ops
            .iter()
            .find(|op| matches!(&op.raw, Stmt::TokenDecl { .. }))
            .expect("the `token t { a }` deferred op");
        assert_eq!(token_op.kind, DeferredBodyOpKind::TokenRule);
        assert!(token_op.chunk.is_none());
        assert!(token_op.declared_vars.is_empty());

        let class_op = plan_r
            .deferred_body_ops
            .iter()
            .find(|op| matches!(&op.raw, Stmt::ClassDecl { .. }))
            .expect("the `my class Inner { }` deferred op");
        assert_eq!(class_op.kind, DeferredBodyOpKind::TypeDecl);
        assert!(class_op.chunk.is_some());
        assert!(class_op.declared_vars.is_empty());

        // Every other deferred op here is a `Plain` statement that is
        // compiled with the role.
        for op in &plan_r.deferred_body_ops {
            if op.kind == DeferredBodyOpKind::Plain {
                assert!(op.chunk.is_some(), "no chunk for {op:?}");
            }
        }
    }

    /// ADR-0019 G2 (architectural guard): `legacy_body` was dropped from
    /// `CompiledSubDeclPlan`/`CompiledClassDeclPlan`/`CompiledRoleDeclPlan` by
    /// C6/D6/D9 — reintroducing it on any of the three would be a regression
    /// to the tree-walk era this ADR exists to retire. `CompiledProtoDeclPlan`
    /// is the one deliberate, permanent exception (C8's own scoping note:
    /// `call_proto_function`'s interpreter fallback and
    /// `vm_resolve_trivial_proto_candidate` both still need it), so this test
    /// asserts the field is present there and absent everywhere else, rather
    /// than banning the name outright. `Vec<T>`'s derived `Debug` never omits
    /// a field, so a struct-literal field boundary check on the formatted
    /// output ("legacy_body:", not a bare substring match — `alternate_body`
    /// or similar would otherwise false-negative) is a real regression guard,
    /// not a tautology: it fails to compile only if the field is renamed, and
    /// fails at runtime if it is reintroduced under this exact name.
    #[test]
    fn legacy_body_survives_only_on_the_proto_decl_plan() {
        let (stmts, _) = crate::parse_dispatch::parse_source(
            "sub f($x) { $x };
             proto sub p($x) {*}; multi sub p(Int $x) { $x };
             role R { method rm { 1 } };
             class C does R { method cm { 2 } }",
        )
        .expect("source parses");
        let (code, _) = Compiler::new().compile(&stmts);

        let has_legacy_body_field = |debug: &str| debug.contains("legacy_body:");

        let sub_plan = code
            .sub_decl_plans
            .iter()
            .find(|plan| plan.name == crate::sym!("f"))
            .expect("sub f declaration plan");
        assert!(
            !has_legacy_body_field(&format!("{sub_plan:?}")),
            "CompiledSubDeclPlan must not carry legacy_body"
        );

        let class_plan = code
            .class_decl_plans
            .iter()
            .find(|plan| plan.name == crate::sym!("C"))
            .expect("class C declaration plan");
        assert!(
            !has_legacy_body_field(&format!("{class_plan:?}")),
            "CompiledClassDeclPlan must not carry legacy_body"
        );

        let role_plan = code
            .role_decl_plans
            .iter()
            .find(|plan| plan.name == crate::sym!("R"))
            .expect("role R declaration plan");
        assert!(
            !has_legacy_body_field(&format!("{role_plan:?}")),
            "CompiledRoleDeclPlan must not carry legacy_body"
        );

        let proto_plan = code
            .proto_decl_plans
            .iter()
            .find(|plan| plan.name == crate::sym!("p"))
            .expect("proto sub p declaration plan");
        assert!(
            has_legacy_body_field(&format!("{proto_plan:?}")),
            "CompiledProtoDeclPlan is the one accepted permanent legacy_body exception (C8)"
        );
    }
}
mod adverb_interp;
mod amp_scope;
mod assign_operator_routine;
mod assign_value_operand;
mod attr_aggregate_slot;
mod class_body_inline;
mod class_body_order;
mod class_body_types;
mod code_var_direct_call;
mod deferred_slip;
mod expr_call_result;
mod fatalize;
mod for_param_where;
mod handler_visible_decls;
mod lazy_named_arg;
mod method_named_args;
mod mop_macro_call;
mod mu_bind_decl;
mod outer_frame_vars;
mod parse_time_begin_value;
mod pointy_without_topic;
mod proto_hoist;
mod pure_unit;
mod reduction_named_args;
mod topic_choice;
mod topic_container;
mod topic_writing_matcher;
mod topicless_with;
mod type_body_hides_imports;
mod typed_scalar_container;
mod undefine_target;
mod unit_hidden_names;
use unit_hidden_names::routine_may_name;
mod assigned_element;
mod atomic_elem_forms;
mod atomic_target;
pub mod begin_use;
mod bind_ternary;
mod block_imported_vars;
mod block_lexical_routines;
mod block_lexical_types;
mod block_lexsubs;
mod block_operator_sets;
mod body_constants;
pub mod body_scans;
mod call_arg_index_assign;
mod choice_root;
pub mod compile_inputs;
mod container_choice;
mod nested_method_arg;
mod thunk_state;
pub use mutsu_syntax::compile_session;
mod assign_targets;
#[doc(hidden)]
pub mod const_fold;
pub mod constant_container;
mod container_identity;
pub mod control_block;
mod control_block_placeholder;
mod control_block_scope;
mod control_for;
mod control_for_tail;
mod control_if;
mod control_repeat;
mod copied_params;
mod core_named_types;
mod dd_call;
mod decl_plan;
mod decl_reset;
mod destructure_lane;
mod dynamic_key_choice;
mod elsif_condition_decls;
mod enclosing_names;
mod enter_phaser_exprs;
mod eval_caller_vars;
mod expr;
mod expr_andthen;
mod expr_binary;
mod expr_block;
mod expr_block_decl_helpers;
mod expr_call;
mod expr_closure;
mod expr_data;
mod expr_feed;
mod expr_helpers;
mod expr_incdec_nested;
mod expr_incdec_ternary;
mod expr_index_assign_emit;
mod expr_index_concat_assign;
mod expr_method;
mod expr_method_var_index;
mod expr_multidim_bind;
mod expr_nested_step;
mod expr_ops;
mod expr_postfix;
mod expr_routine_literal;
mod expr_unary;
mod for_multi_slot;
mod for_own_map;
mod for_param_source;
pub mod for_topic_alias;
mod for_topic_mirror;
mod frame_lexical_ast_scan;
mod frame_lexical_family;
mod frame_lexical_hoist;
pub mod frame_lexical_inherit;
pub mod frame_lexical_routines;
mod gather_body;
mod given_topic_slot;
mod given_when_ladder;
mod helpers;
mod helpers_ast_utils;
mod helpers_block_inline;
mod helpers_call_args;
mod helpers_control_flow;
mod helpers_do_expr;
mod helpers_dynamic;
mod helpers_method_body;
mod inner_routine_escape;
mod interp_block;
mod junction_arg;
mod list_assign_slices;
mod list_assign_values;
mod list_item_cells;
mod literal_index_assign;
mod loop_condition_decls;
mod loop_param_slots;
mod method_body_captures;
mod my_over_our;
mod package_homes;
mod pending_dynamics;
mod phaser_state;
pub mod readonly_return_params;
mod redeclared_variable;
mod routine_answers;
mod routine_block_return;
mod scalar_source_callback;
mod scope_phasers;
mod self_reading_container_decl;
mod short_circuit;
mod stash_entry_var;
mod store_order;
mod str_eq_local_const;
mod thunk_variables;
mod type_beside_scalar;
mod with_defined;
mod with_topic_alias;
mod written_packages;
pub use helpers_method_body::method_body_key;
pub use mutsu_syntax::op_names as helpers_ops;
mod helpers_phaser_try;
mod helpers_phasers;
mod helpers_placeholder_binds;
mod helpers_stmt_analysis;
mod helpers_sub_body;
mod hoist_nested_types;
mod lazy_body_env_sync;
mod lazy_body_reads;
mod lexical_type_shells;
mod loop_last_state;
mod phaser_import_scope;
mod used_ahead;
pub use mutsu_core::lex_scope;
mod bind_local_scalar;
mod caller_stash_store;
mod lexical_stash;
mod lexsub_aliases;
mod method_sub_forms;
mod method_values;
mod mixin_rhs;
mod module_unit_sets;
mod module_variable;
mod native_args;
pub(crate) mod native_operand;
mod native_store_coercion;
mod native_views;
mod nqp_atomic_forms;
mod nqp_cond_forms;
pub mod nqp_container_test;
pub mod nqp_forms;
mod nqp_istype_site;
mod nqp_lexical_forms;
mod nqp_loop_control;
mod nqp_native_operand;
mod nqp_object_forms;
mod nqp_p6_forms;
mod nqp_storage_adopt;
mod nqp_typed_lowering;
mod numeric_operand_names;
mod outer_ref;
mod outer_types;
mod outer_words;
mod outside_scopes;
mod own_match_var;
mod own_pad_write;
mod package_runtime_body;
mod package_stash_assign;
mod package_traits;
mod primed_args;
mod protect_region;
mod proto_decl;
mod pseudo_stash_store;
mod require_stubs;
mod resolve;
mod runtime_key_store;
mod static_info;
mod static_outer;
mod symbolic_name_store;
mod type_alias_resolve;
mod type_decl_names;
mod type_decl_value;
mod type_redeclaration;
mod will_complain;
pub use core_named_types::make_core_named_types_lexical;
pub use hoist_nested_types::{is_plain_value, nested_type_decls};
pub use method_sub_forms::is_method_sub_form_mark;
pub use module_variable::{resolve_module_variable, undeclared_scope_variable};
pub use package_runtime_body::CLASS_LEXICAL;
pub use repeated_constants::make_repeated_constants_lexical;
mod late_hoists;
pub(crate) mod late_writes;
mod own_list_routines;
mod param_chunks;
mod readonly_scalar_binds;
mod rebound_scalars;
mod regex_qq_thunks;
mod repeated_constants;
mod retry_scan;
mod role_value_params;
pub mod signature_code;
mod static_call_args;
mod stmt;
mod stmt_nested_decl;
mod stmt_synthetic;
mod subscript_target;
mod subset_decl;
mod subst_thunk;
pub mod sunk_tail;
mod take_stmt;
mod temp_method;
mod term_constants;
mod trir_call;
mod trir_forward;
mod whenever_scope;
mod where_constraint_subset;

/// What a bare `name(...)` call reaches among the `&name` bindings in scope
/// (`Compiler::amp_binding_state`).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum AmpBinding {
    /// No `&name` binding is in scope.
    None,
    /// A `my &name` binding (or `&name` parameter) is the nearest meaning.
    Visible,
    /// A binding is in scope, but a nearer scope declares `sub name`.
    ShadowedByRoutine,
}

#[derive(Clone)]
pub struct Compiler {
    code: CompiledCode,
    /// This compiler only hosts the closure body that becomes its code (a
    /// method body, `compile_method_closure_body`): that body *is* the code
    /// this compiler's static descriptor names, so it shares the descriptor
    /// instead of nesting under it (ADR-21159).
    static_vessel: bool,
    local_map: HashMap<String, u32>,
    /// Open `Stmt::LoopExitGuard` regions: the guard op's index and the
    /// NEXT / UNDO+LEAVE queues `Stmt::LoopExitGuardEnd` lays out after it.
    loop_exit_guards: Vec<(usize, Vec<Stmt>, Vec<Stmt>)>,
    /// Whether `use fatal` is textually active at the point currently being
    /// compiled (#9521) — a compile-time mirror of the runtime `fatal_mode`
    /// flag `use fatal;`'s own statement sets. `use fatal` is lexical in real
    /// Raku: a named routine's own body must run under the pragma state of
    /// ITS OWN declaration site, not whatever a caller's dynamic `fatal_mode`
    /// happens to be at the call. Set when compiling a `use fatal;` statement,
    /// saved/restored around a block that owns an import scope (mirroring the
    /// runtime `ImportScope` region), and read into
    /// `CompiledFunction::captured_fatal_mode` at each sub/method body's own
    /// compile site.
    fatal_pragma_active: bool,
    /// Whether a `no fatal` after them switches the `use fatal`s of the scope
    /// being compiled off (`Compiler::own_fatal_pragma`).
    fatal_pragma_cancelled: bool,
    /// Whether the code being compiled is lexically inside a `try` block's
    /// body (rakudo's `set-fatalize-failures`), including nested closures
    /// and routines, so each call result passes `OpCode::FatalizeCallResult`
    /// (#18624). `use fatal` (`fatal_pragma_active`) does the same.
    fatalize_calls: bool,
    /// The names and keys of the `state` variables of the code this one compiles
    /// again (`phaser_state.rs`), in source order.
    origin_state_keys: Vec<(String, Symbol)>,
    /// Set for a callback whose whole body is compiled as one `do` block, until
    /// that block is reached: it is the callback's own block, not one in it,
    /// and its runs share its `state`.
    pub body_is_do_block: bool,
    /// The expressions (by address) whose call result is NOT fatalized: the
    /// direct operand of a truth or definedness test (`r() || 5`,
    /// `if r() {}`, `!r()`, `defined r()`), as in rakudo. Filled only in a
    /// fatal scope, by the expression or statement that consumes the operand,
    /// and drained when the operand is compiled.
    fatalize_exempt: Vec<usize>,
    /// The indices (by address) of the positional subscripts being compiled
    /// in a fatal scope whose spelling does not tell a slice from one element,
    /// each with the local that records which it is
    /// (`OpCode::NoteSliceIndex`).
    fatal_slice_indices: Vec<(usize, u32)>,
    /// ADR-8751 stage 1: the lexical import set ids of the `use`-blocks
    /// enclosing the code being compiled, outermost first. A bareword call
    /// compiled while it is non-empty gets an `OpCode::LexImportCall`
    /// prefix. Nested routines and closures inherit it.
    lexical_import_chain: Vec<Symbol>,
    /// How many of them stand around the package whose body this compiles
    /// (`NestedMethodCaptureSpec::import_sets` lists the others).
    package_import_mark: usize,
    /// The import regions (`OpCode::ImportScope::region`) of the blocks
    /// enclosing the code being compiled, outermost first. Nested routines
    /// and closures inherit it and record it as
    /// `CompiledCode::enclosing_import_regions`.
    import_region_chain: Vec<Symbol>,
    /// For each set of `lexical_import_chain`, how many routine declarations
    /// (`inherited_scope_routine_decls` then `scope_routine_decls`) were noted
    /// when it was opened. A plain routine noted after that mark is declared
    /// in the set's block or below it, and wins over the set's imports of the
    /// same name (`{ use M <f>; sub f {...} }` is a redeclaration in Rakudo;
    /// mutsu lets the local sub win), so a call of the name carries no
    /// `LexImportCall` for the set.
    lexical_set_decl_mark: HashMap<Symbol, usize>,
    /// How many scope frames were open, those of the enclosing compilations
    /// included, when a block opened an import set (`import_hides_amp`).
    lexical_set_scope: HashMap<Symbol, usize>,
    /// The main unit's top-level import sets whose `use` the compile has not
    /// reached yet (`defer_unit_lexical_use_sets`).
    deferred_unit_sets: Vec<Symbol>,
    /// The names a module unit's top level declares itself, which its
    /// `use`s do not bind in its pad (`module_unit_sets`); `None` outside a
    /// module unit's mainline.
    module_unit_own_names: Option<std::collections::HashSet<String>>,
    /// The source line of each main-unit top-level `use` that has a set.
    unit_set_line: HashMap<Symbol, i64>,
    /// The sets of `lexical_import_chain` the main unit's own top-level `use`
    /// opened (as opposed to a block's `use` of the same import list).
    unit_active_sets: HashSet<Symbol>,
    /// The implicit definedness smiley (`":D"` / `":U"`) a textually active
    /// `use variables :D/:U` adds to every typed variable declared from this
    /// point on in the same lexical scope (#9990). `None` for no pragma or
    /// `use variables :_`. Lexical like `fatal_pragma_active`: set by the
    /// `use variables` statement, snapshotted/restored at every block
    /// boundary (`LexicalScopeSnapshot`) and inherited by nested closure,
    /// routine and method bodies. It is applied at COMPILE time
    /// (`Compiler::variables_pragma_constraint`), so the smiley becomes part of
    /// the declaration's persisted constraint and every later reassignment
    /// checks it — and nothing leaks into code compiled outside the scope.
    variables_pragma: Option<&'static str>,
    /// ADR-0110 §3.3: routines this compile registered with a TRIR chunk,
    /// keyed by (name, positional arity), so a later call site in the same
    /// compile can resolve the callee without a name. Populated by the single
    /// site that attaches a chunk (`helpers_sub_body.rs`).
    trir_routines: HashMap<(String, usize), (crate::symbol::Symbol, u64)>,
    /// What a call of each routine declared around here answers
    /// (`routine_answers.rs`).
    routine_answers: routine_answers::RoutineAnswers,
    /// ADR-19656: the current scope's routine declarations and the forward
    /// `CallGen` sites waiting for them (`trir_forward.rs`).
    trir_forward: trir_forward::TrirForwardScope,
    /// Lexical scope stack for local-slot allocation (§1.4 groundwork). Pushed and
    /// popped at every block boundary (`push_dynamic_scope_lexical` /
    /// `pop_dynamic_scope_lexical`); each frame records the names declared in that
    /// scope via [`Self::declare_local`], the single declaration entry point.
    ///
    /// This is intentionally INERT today — `declare_local` still resolves slots
    /// like `alloc_local` (a nested `my $x` shares the outer `$x`'s slot), so there
    /// is no behavior change and no duplicate names in `code.locals`. The map value
    /// (`Option<u32>` = the pre-declaration slot to restore on scope exit) is the
    /// shape the future fix needs; it is left `None` for now.
    ///
    /// Giving a shadow its own fresh slot — the actual collision fix — is deferred
    /// because it breaks the VM's by-name runtime slot resolution and env↔slot
    /// coherence, and must be done as one campaign with §1.5 (remove name-based
    /// slot resolution) and §1.3 (collapse the dual store). See docs/archive/analysis-2026-09.md §1.4.
    /// Frame 0 is the compilation-unit / routine top level and is never popped.
    local_scopes: Vec<std::rc::Rc<lex_scope::ScopeFrame>>,
    /// The `local_scopes` depths (frame index + 1) of the frames that hold a
    /// `use`/`import`/`no` statement of their own, ascending. Each such block
    /// runs inside a run-time `ImportScope`, which is where its imports are
    /// recorded; a `MY::` naming the frame reads its routines from there
    /// (see [`Self::emit_lexical_stash`]).
    import_scope_levels: Vec<usize>,
    /// The routines (`sub`/`multi`/`proto` declarations) each active scope
    /// frame declares, as `(local_scopes depth, name)`. Routines are not
    /// scope-frame entries (an `&name` entry there means a `my &name`
    /// binding), so a `MY::` naming the frame lists them from here.
    scope_routine_decls: Vec<(usize, Symbol)>,
    /// `scope_routine_decls` of the compiler this body is nested in.
    inherited_scope_routine_decls: Vec<(usize, Symbol)>,
    /// The plain routines each active block scope of this compilation binds
    /// for the closures nested in it, as `(local_scopes depth, name)`; see
    /// `block_lexsubs.rs` (ADR-12529 phase 2).
    block_lexsub_decls: Vec<(usize, Symbol)>,
    /// Those of `scope_routine_decls` that a `multi` declares.
    scope_multi_decls: Vec<(usize, Symbol)>,
    /// Those of `block_lexsub_decls` that a scope further in hides.
    hidden_lexsub_decls: Vec<(usize, Symbol)>,
    /// The scope level at which the mainline's hidden routines are recorded in
    /// it (`note_hidden_lexsubs`), if any are.
    hidden_lexsub_level: Option<usize>,
    /// The `my regex` / `token` / `rule` names of the active scopes with their
    /// scope level, which `MY::` lists as `&name`.
    scope_rule_decls: Vec<(usize, Symbol)>,
    /// The names among the block-declared routines (`block_lexsub_decls`,
    /// `enclosing_lexsubs`) that a `my regex` declares.
    lexical_rules: Vec<Symbol>,
    /// Mainline blocks whose routines may be block-lexical frame lexicals,
    /// innermost last (ADR-20766, `block_lexical_routines.rs`).
    block_lex_marks: Vec<block_lexical_routines::BlockLexMark>,
    /// The `local_scopes` levels of the scopes pushed for a desugar that owns
    /// no declarations (`push_dynamic_scope_lexical`'s `owns_decls`).
    decl_transparent_levels: Vec<usize>,
    /// The spellings of the lexical types (`my class`/`my role`) the unit's
    /// mainline blocks declare (ADR-20766, `record_unit_hidden_lexicals`).
    unit_block_lexical_types: std::collections::HashSet<String>,
    /// Sub declaration plans (by decl index) whose static view
    /// (`CompiledSubDeclPlan::static_view_slots`) is baked when the scope at
    /// the given depth closes (ADR-12529 amendment A1 (b)).
    static_view_pending: Vec<(usize, u32)>,
    /// The block-declared routines of the enclosing compilations that a bare
    /// name in this closure body reaches through its binding, not by name
    /// (`block_lexsubs.rs`). Empty outside closure bodies.
    enclosing_lexsubs: Vec<Symbol>,
    /// The rules (`my regex g`) this routine or closure body and the ones
    /// around it declare, which a regex literal calls as `<g>` (`regex_rule_captures`).
    enclosing_rules: Vec<Symbol>,
    /// The routines of this routine body its closures read as bindings
    /// though they are registered (`note_registered_lexsubs`).
    registered_lexsubs: Vec<Symbol>,
    /// The routines the type body whose methods are being compiled declares
    /// (`body_routine_names`).
    type_body_routine_names: Vec<Symbol>,
    /// The `sub`s of each class or role body around the code compiled here,
    /// the innermost last, with how many scopes are around that body
    /// (`Self::routine_of_scope_hides`).
    type_body_subs: Vec<(usize, std::rc::Rc<HashSet<Symbol>>)>,
    /// The routines of the type bodies around the code being compiled that hide
    /// an import (`type_body_hides_imports.rs`).
    type_body_import_hiders: Vec<Symbol>,
    /// `(set, name)`: the imports that a routine around the call of an `EVAL`
    /// or around a regex literal hides from the code compiled here.
    hidden_imports: std::sync::Arc<Vec<(Symbol, Symbol)>>,
    /// The routines the scopes around this method body or declaration chunk
    /// declare (`own_list_routines.rs`). They only tell what a name means:
    /// calls reach them by name or through `enclosing_lexsubs`.
    outer_routine_names: Vec<Symbol>,
    /// The lexical types (`my class`/`my role`) each active block scope of
    /// this compilation declares, as `(local_scopes depth, name)`; see
    /// `block_lexical_types.rs` (#17711).
    block_lexical_type_decls: Vec<(usize, Symbol)>,
    /// The `my subset`s each active mainline block scope declares, as
    /// `(local_scopes depth, name)`: block-only type names a unit-level
    /// routine must not resolve to (ADR-20766, `record_unit_hidden_lexicals`).
    block_lexical_subset_decls: Vec<(usize, Symbol)>,
    /// The block-declared lexical types of the enclosing compilations that a
    /// bare name in this closure body reads through the captured type-only
    /// binding (`block_lexical_types.rs`). Empty outside closure bodies.
    enclosing_lexical_types: Vec<Symbol>,
    /// Set by a runtime path that compiles a closure body's AST as a whole
    /// compilation (the inline `map`/`grep` path): the top level is that
    /// block's scope, so its routines are bindings for the closures nested
    /// in it (`block_lexsubs.rs`).
    top_level_is_block_body: bool,
    /// The unit is one pure expression (`pure_unit.rs`, ADR-22586 D6).
    pure_expression_unit: bool,
    /// Declarations the NEXT [`Self::push_local_scope`] starts its frame with.
    /// A multi-parameter `for` loop declares its parameters before its body's
    /// scope frame is pushed; they belong to that frame (Raku puts a block's
    /// signature in the block's own scope), so they are parked here instead of
    /// getting a frame of their own, which would add a spurious level to every
    /// `OUTER::`/`CALLER::` resolved in the body.
    pending_scope_frame: Option<lex_scope::ScopeFrame>,
    /// Slots of multi-param `for` loop parameters whose names had no slot
    /// before their loop and were removed from `local_map` when it ended, so
    /// the name resolves by name again after the loop. Reused by
    /// [`Self::alloc_local`] for the next binding of the same name.
    retired_loop_param_slots: HashMap<String, u32>,
    /// The slot a name had in an ended sibling block before a `state` variable
    /// of the name took one of its own (`declare_state_local`).
    slots_before_state: HashMap<String, u32>,
    /// The `&`-names whose declaration-only half the BEGIN prologue split off
    /// (`VarMarks::static_bind_half`) and whose binding declaration has not
    /// compiled yet. Once the prologue has ended (`prologue_ended`), a closure
    /// compiled before that binding sees them as forward references, not as
    /// outer code variables to capture (#16351).
    static_half_amp: std::collections::HashSet<String>,
    /// The compile has passed `Stmt::BeginPrologueEnd`: what follows is the
    /// unit's run-time remainder.
    prologue_ended: bool,
    /// The ENCLOSING compilation's scope chain (outermost first), for compilers
    /// that are compiling a nested body. `local_scopes` stops at the routine /
    /// closure boundary because slot allocation does, but the *lexical* chain does
    /// not — and `$::($name)::x` has to be answered against the whole thing, since
    /// it learns its target name too late to be answered any other way. Empty for a
    /// compilation unit's own compiler. See [`lex_scope::LexScopeChain`].
    enclosing_scopes: Vec<std::rc::Rc<lex_scope::ScopeFrame>>,
    /// The static scopes around the declaration that a chunk of its own (an
    /// attribute's default, a statement of a class body) belongs to. Names
    /// resolve without them there; they only tell an `EVAL` in the chunk which
    /// names are declared ([`Self::note_eval_scope_names`]).
    declaring_scopes: Vec<std::rc::Rc<lex_scope::ScopeFrame>>,
    /// The scope of the class body whose parts are being compiled: the
    /// variables it declares. Each statement of the body and each method is a
    /// chunk of its own, compiled with this scope around it.
    type_body_scope: Option<std::rc::Rc<lex_scope::ScopeFrame>>,
    /// `ScopeFrame::body_terms` of the class bodies declared here, by
    /// `ScopeFrame::type_body`: the run-time part of a body that was split
    /// ([`Stmt::PackageRuntimeBody`]) holds none of its declarations.
    declared_body_terms: HashMap<String, Vec<lex_scope::BodyTerm>>,
    /// The types of the class bodies declared here, by the same key, for the
    /// same part of them.
    declared_body_types: HashMap<String, class_body_types::ClassBodyTypes>,
    /// Whether this chunk is a statement of a class body: what it declares
    /// belongs to the body's scope, the innermost of `enclosing_scopes`.
    runs_in_type_body: bool,
    /// The `&name` bindings a bare `name(...)` call reaches at the site that
    /// declares the routine owning a precompiled signature chunk
    /// ([`Compiler::compile_param_chunk`]). The chunk is compiled with no
    /// scope frames of its own, so without this a default `= h()` under a
    /// `my &h` compiled as a registry call and reached the unit's `sub h`
    /// whenever the by-name view of `&h` was stale (#22041).
    param_chunk_visible_amps: std::collections::HashSet<String>,
    /// What an `EVAL`'d unit sees of the call around it (`eval_caller_vars.rs`).
    eval_caller_vars: eval_caller_vars::EvalCallerVars,
    /// Names the compilation unit writes through `OUTER::` (`$OUTER::x = 1`,
    /// `$OUTER::x := $y`, `$OUTER::x++`, any mention of `@OUTER::a` /
    /// `%OUTER::h`), each with whether one of those
    /// writes is a `:=`. A declaration of such a name shares its binding in a
    /// cell from the start (see `outer_ref`), so a write that later reaches it
    /// past a shadow lands where the slot, the env and every capture see it.
    /// Shared with the nested compilers of the unit.
    outer_write_names: std::sync::Arc<std::collections::HashMap<String, bool>>,
    /// The `OUTER::` keys of the variables that open scopes of this frame
    /// declare further down and share from their entry
    /// ([`OpCode::ShareLaterDecl`]).
    keys_shared_ahead: std::collections::HashSet<String>,
    /// The `LEXICAL::{$key}` being compiled is the one for a key that names no
    /// variable declared further down (`compile_later_lexical_choice`).
    later_keys_ruled_out: bool,
    /// The names the unit looks up through `CALLERS::` or in a caller's scopes
    /// (`CALLER::LEXICAL::<$x>`): a closure keeps the enclosing scopes' ones it
    /// does not mention itself, as its own frame may be the one that is asked.
    caller_scope_names: std::sync::Arc<std::collections::BTreeSet<String>>,
    /// The lexical frame a role's parameter list (`role R[&f, $x]`) opens
    /// around its body, set only while that role's method bodies compile.
    /// Method bodies compile on a fresh compiler with no enclosing scopes, so
    /// without this a bare `f()` in `method g { f() }` would not know `&f` is
    /// a lexical and would dispatch to an outer `sub f` instead.
    role_param_scope: Option<lex_scope::ScopeFrame>,
    /// Set while a role's method bodies compile. A role body is a scope of
    /// its own between its methods and the program scope -- its parameters
    /// (`role Native[Routine $routine]`) and lexicals are bound when the role
    /// is composed -- so its methods do not link to the program scope
    /// (`CompiledCode::outer_is_unit`, ADR-12529).
    in_role_body: bool,
    /// Set for all the code written in a role's body, routines nested in its
    /// methods and `sub`s included (`CompiledCode::declared_in_role`).
    in_role_code: bool,
    /// The role type parameters (`role R[@l, %d, $v]`) around the code being
    /// compiled. The composed class binds them when a role method runs, so a
    /// role method or a closure in it never captures them as upvalues of the
    /// frame that created it (ADR-0039 §4.2, #9895).
    role_type_param_names: Vec<String>,
    /// Index (within `local_scopes`) of this compilation UNIT's outermost scope —
    /// the scope `UNIT::` names. 0 for a file's own compiler; an `EVAL`'d unit
    /// (`mark_as_eval_unit`) pushes an empty wrapper frame first so that
    /// `OUTER::` from its mainline lands on nothing, which also means its true
    /// mainline is one frame in — so `UNIT::` must stop there, not at the wrapper.
    unit_root_scope: usize,
    /// For code nested in another frame of the unit: the index, in
    /// `enclosing_scopes`, of the unit's outermost scope.
    enclosing_unit_root: usize,
    /// Scopes above `unit_root_scope` that belong to the routine body itself, not
    /// to an immediate block inside it: the implicit `try` region a routine
    /// body containing `CATCH` is wrapped in (`in_immediate_block`).
    routine_body_extra_scopes: usize,
    /// This compilation unit declares an `is export` routine: its root scope
    /// holds the unit's `EXPORT` package (`MY::<EXPORT>`, #13854).
    pub unit_exports_routine: bool,
    /// True when this compiler is compiling a routine or closure BODY rather
    /// than a compilation unit's mainline. A `sub`/`multi` declared there is
    /// lexical to that body, so it may shadow a same-named routine belonging to
    /// a different scope — mutsu's routine registry is keyed by package alone,
    /// and without this marker a `sub f` in one sub body made a `multi f` in a
    /// *sibling* body an X::Redeclaration.
    in_lexical_scope: bool,
    /// Routine names this body declares more than once in a way that conflicts
    /// (not every declaration is `multi`). Those must NOT be marked lexical:
    /// the conflict is inside this one scope, so it is a genuine
    /// X::Redeclaration and the runtime check has to keep seeing it. Computed
    /// once from the body's own statements, so it does not depend on how many
    /// times a declaration is compiled (the hoist pass compiles each twice).
    lexical_dup_routines: HashSet<String>,
    /// Declaration plans emitted by the hoist pass, as
    /// `(routine name, site fingerprint, decl plan index)`.
    ///
    /// A sub declaration is registered twice: once from the hoist pass at the
    /// top of its block, and once in source order. Only the source-order site
    /// compiles the body, so only it can record `compiled_routine_keys` — which
    /// leaves the hoisted registration installing a routine with no bytecode.
    /// For a single sub the later install simply replaces it, but a `multi`
    /// candidate is *appended* to its name's candidate set, so the bytecode-less
    /// hoisted candidate survives and answers calls. The source-order site
    /// therefore back-fills its keys into the matching hoisted plan (same name
    /// and same `sub_registration_fingerprint`, i.e. the same declaration).
    ///
    /// The flag says that the plan runs at the entry of the declaring scope
    /// ([`crate::ast::DeclPass::entered`]), not ahead of the unit.
    hoisted_sub_plans: Vec<(crate::symbol::Symbol, u64, u32, bool)>,
    /// The `proto`s a scope's entry registered ahead of its `multi`s
    /// (`hoist_protos`, #20907), by name and name position: their
    /// in-sequence compile registers nothing.
    hoisted_protos: Vec<(crate::symbol::Symbol, u32, u32)>,
    /// hoisted class/role shell registrations emitted by
    /// `hoist_type_decl_shells`, as `(decl_id, decl plan index)`. The shell
    /// carries a subset of the source-order declaration's body, so when that
    /// declaration's env-sync reads are bounded the shell's are too, and the
    /// source-order site marks it bounded with its own plan (#11116).
    hoisted_type_shells: Vec<(u64, u32)>,
    /// The unit-level shell registrations (`hoist_type_decl_shells`) held
    /// back until the unit's leading `use`s have compiled, as decl plan
    /// indices: `Some` while the unit-level hoist collects them. A shell at
    /// the head of the unit registered its type ahead of those imports, so a
    /// role body's `sub calloc(size_t ...) is native` saw `size_t` before
    /// `use NativeCall` imported it (#18092). Right after the last leading
    /// import, the shell still precedes every statement that runs user code.
    deferred_type_shells: Option<Vec<u32>>,
    /// The shells `deferred_type_shells` collected, emitted once the
    /// top-level statement at address `type_shells_after` has compiled.
    pending_type_shells: Vec<u32>,
    /// The nested constants of an `EVAL`ed unit whose values the prologue
    /// leaves in slots: the package name of each and the read of its slot.
    slot_constants: Vec<(String, Expr)>,
    /// The address of the unit's last leading `use` (see
    /// `deferred_type_shells`); 0 when no shells are pending.
    type_shells_after: usize,
    /// The shells of lexical types that register ahead of a statement, by the
    /// address of that statement (`lexical_type_shells`).
    lexical_type_shells: Vec<(usize, Vec<Stmt>)>,
    /// Track type constraints for local variables (for compile-time literal checks).
    local_types: HashMap<String, String>,
    /// The typed parameters of this chunk whose name can be bound again
    /// (`Int $x is copy`): `$x := V` checks `V`, so it is no fused bind
    /// (`bind_local_scalar`), and its variables declared by a bind
    /// (`my Int $x := $y`), whose container is another variable's or none.
    /// Not in `local_types`, whose other readers judge
    /// declared variables.
    rebindable_typed_params: HashMap<String, (String, Option<u32>)>,
    /// Names declared by a plain `my <native> $x` scalar declaration, which a
    /// direct read boxes (`SmartMatchLhs::Var::boxed_native`). A parameter of
    /// the same name removes the entry.
    boxed_native_scalars: HashSet<String>,
    /// The `with` temps (`__with_tmp_N`) whose condition is a value
    /// expression, not a location: a literal, an operator, a routine or method
    /// call. The `given` over such a temp binds a read-only topic (#20087);
    /// an `is rw` call still hands back its container, which the op aliases.
    with_value_temps: HashSet<String>,
    /// The hidden lexicals that hand a control statement's value to its block
    /// (`if 5 -> *@a { }`), whose source answers a value in no container
    /// ([`Compiler::note_hidden_arg`]).
    bare_hidden_args: HashSet<String>,
    /// How the atomic routine being compiled was spelled at its call site, and
    /// whether it is an integer-only `nqp::` op. Set around the lowering of the
    /// call by `with_atomic_spelling`; read by `atomic_target.rs`.
    atomic_spelling: Option<atomic_target::AtomicSpelling>,
    /// Names of `@`/`$` variables whose CURRENT declaration provably denotes a
    /// value with no container behind its own items — a `:=` bind of an `@`
    /// name to an immutable Positional (`my @a := (1,2,3)`), or a `$` name
    /// (bound or plain-assigned) holding such a value (`my $s = (1,2,3).Seq`).
    /// Populated at `Stmt::VarDecl` compile time (see its arm in `stmt.rs`) and
    /// consulted by [`Compiler::receiver_provably_yields_bare_items`], which
    /// extends the syntactic-literal oracle
    /// ([`Compiler::for_iterable_yields_bare_items`]) to a bare variable
    /// reference. Every declaration of a name updates or clears the entry, so
    /// a later reassignment (`$s = 42`) or an inner shadowing `my` cannot leave
    /// a stale `true` behind; scoped like `user_listop_shadows` in
    /// [`crate::compiler::helpers_dynamic::LexicalScopeSnapshot`] so a nested
    /// block's declarations do not leak into the enclosing scope.
    provably_bare_receiver_vars: HashSet<String>,
    /// Sigil-less names of the enclosing routine's NATIVE-typed `is rw`
    /// parameters (`sub f(int $p is rw)` records `"p"`).
    ///
    /// Such a parameter is bound to a *native reference* to the caller's
    /// location rather than to a `Scalar`, which is why rakudo lets `++$p`
    /// be handed straight on to another native `is rw` parameter: the
    /// increment writes through the reference and yields the reference again.
    /// Every other operand shape rakudo rejects (`my int $x; f(++$x)` and a
    /// non-native `$p is rw` both die), so this set is the exact gate that
    /// keeps [`Compiler::native_rw_param_incdec_operand`] as narrow as
    /// rakudo is. Seeded per routine body; a nested non-routine block
    /// inherits it, since the parameter stays lexically visible there.
    native_rw_params: HashSet<String>,
    /// The native-typed parameters in scope that bind a *value*, not a
    /// container (no `is rw` / `is copy` / `is raw`): rakudo answers
    /// `nqp::iscont_i($i)` / `nqp::isrwcont($i)` with 0 for `sub f(int $i)`
    /// while a `my int $i` is a native container (ADR-11553 §3.2). Seeded with
    /// `native_rw_params` and inherited the same way.
    native_ro_params: HashSet<String>,
    compiled_functions: CompiledFns,
    /// The lexicals this unit's nested blocks declare (`pop_local_scope`),
    /// and the routines declared at the unit's top level whose bodies name
    /// lexicals by string. When the unit's compile finishes, each such
    /// routine records the block-only names as hidden from its view of the
    /// program scope (`CompiledCode::unit_hidden_lexicals`, #13604).
    unit_block_lexicals: HashSet<String>,
    unit_reflective_sub_keys: Vec<crate::symbol::Symbol>,
    /// Every other routine declared at the unit's top level: its frame hides
    /// the block-only lexicals its code names (`record_unit_hidden_lexicals`).
    unit_top_sub_keys: Vec<crate::symbol::Symbol>,
    current_package: String,
    /// True when compiling inside a `unit module`/`unit class`/`unit role`
    /// body. Used to pre-qualify class/role declarations with the package
    /// prefix at compile time, since the runtime does not get a
    /// PackageScope opcode for unit declarations.
    pub in_unit_package: bool,
    /// Code-variable names declared as class-body statics. Class-body
    /// statements are compiled in independent chunks, so a later `&name =`
    /// statement cannot see the declaration's local slot. Those assignments
    /// must still target the class package's static store, while an
    /// undeclared routine assignment remains readonly.
    pub class_body_static_code_vars: HashSet<String>,
    /// Code-variable names a class body declares `our` (`our &t`). A later
    /// body statement's `&t = ...` assigns the package variable `&S::t`, so
    /// it is not a routine-name assignment either; unlike
    /// [`Self::class_body_static_code_vars`] the name stays package-qualified
    /// (#19152). A method or sub body inherits the set too: a bodiless `our &t` shares its cell with
    /// `&S::t` as `our &t = ...` does (#19159).
    pub class_body_our_code_vars: HashSet<String>,
    /// The native type of each natively typed attribute of the type whose
    /// method is being compiled: `!x` for `$!x`, `@!x` (the element type).
    native_attributes: std::sync::Arc<HashMap<String, native_args::NativeAttribute>>,
    /// The aliases of native variables and elements, with their type: `$m` and
    /// `\m` of `:= $n`, the topic or raw parameter of a loop over
    /// `my int @n` (see `native_views.rs`).
    native_views: HashMap<String, String>,
    /// The native type of the items the callback compiled next is called
    /// with (`@n.map({ ... })`). Consumed by that callback.
    pending_callback_native: Option<String>,
    /// While a class declaration's methods compile (`add_class_decl_plan`):
    /// the outer names they write, and those they rebind, which the class
    /// body's own declaration of the name gives a shared cell
    /// (`compile_class_body_plan`).
    pub type_body_method_writes: Option<(Vec<Symbol>, Vec<Symbol>)>,
    /// The sigilless `constant`s a class, role or package body around this
    /// code declares in another chunk, as spelled. This chunk must not take an
    /// outer constant of the same name for one of them
    /// (`Compiler::type_body_constant`).
    pub type_body_constants: std::sync::Arc<HashMap<String, body_constants::BodyConstant>>,
    /// The `my` lexicals a class or package body declares at its top level,
    /// in `VarDecl` naming (`x`, `@a`). A class-body statement compiles in a
    /// chunk of its own, and the run-time part of a body the BEGIN prologue
    /// split off (ADR-0134, #10332) compiles apart from its declarations, so
    /// neither sees the declaration's slot. Such a name is still the body's
    /// lexical, not a package variable: [`Self::qualify_variable_name`] keeps
    /// it bare, so it resolves through the package's static store
    /// (`package_lexicals`) as it does from the body's methods.
    pub package_body_lexicals: HashSet<String>,
    /// Those of `package_body_lexicals` that the body itself declares.
    package_own_lexicals: std::rc::Rc<HashSet<String>>,
    /// The constants and sigilless variables of those bodies that are lexicals,
    /// under the names they are stored by.
    package_body_terms: HashSet<String>,
    /// The `our` names the package bodies around a class or role body's
    /// chunk declare, in `VarDecl` naming. Each is also a lexical alias of
    /// its package's variable, which a nested body's statement chunk reaches
    /// by its bare name, as it reaches an enclosing body's `my` (#21009).
    pub enclosing_package_ours: HashSet<String>,
    /// While compiling the run-time part of a split package body
    /// ([`Compiler::compile_package_runtime_body`]): the `our` names the body
    /// declares. Any other bare variable in that part is an enclosing lexical
    /// (or a caller's, in an `EVAL`), never a package variable, so
    /// [`Self::qualify_variable_name`] keeps it bare. `None` elsewhere.
    pub package_runtime_our_names: Option<HashSet<String>>,
    /// An EVAL'd unit that says `no strict` at its top level: its undeclared
    /// bare variables may be package variables, so the run-time part of a
    /// split package body keeps qualifying them.
    pub eval_unit_lax: bool,
    /// The class whose body lexically encloses this code, for a `$?CLASS`
    /// outside a method (a class-body `sub`). It is known at compile time, so
    /// it does not depend on whichever class body ran last. `None` in a role
    /// body, where `$?CLASS` is the consuming class.
    pub static_class: Option<String>,
    pub static_class_hidden: bool,
    /// Compile-time aliases from a constant type object to its target spelling.
    /// Native storage and arithmetic need the target (`int64`), while runtime
    /// diagnostics retain the source alias (`time`).
    pub type_aliases: HashMap<String, String>,
    /// While a scope's routines are hoisted: the types the scope declares
    /// ahead of the routine at hand, spelled and registered
    /// ([`Compiler::hoist_subs_in_order`]).
    hoist_types_seen: Vec<(String, Option<String>)>,
    /// Type aliases visible from an enclosing compiler (routine/closure body).
    pub outer_type_aliases: HashMap<String, String>,
    /// When `Some`, every `my`/`state` variable declaration compiled while the
    /// stack-top frame is active is recorded here. A scope-isolating do-block
    /// expression (e.g. a string-interpolation `{...}`) uses this to learn the
    /// names it declares — including ones nested in expressions (`(state $a)++`)
    /// or shadowing an outer same-name — so its isolating exit reverts exactly
    /// those while letting OUTER-variable mutations persist. A nested closure
    /// compiles in a fresh `Compiler` (own scope) so it never pollutes this.
    /// Each frame carries the [`Self::decl_scope_depth`] of the block's own
    /// scope; a declaration in a deeper scope is not recorded.
    pub block_decl_tracker: Vec<(u32, Vec<String>)>,
    /// How many enclosing lexical scopes a `my` compiled right now is nested
    /// in, counting only scopes that own their declarations: a
    /// `SyntheticBlock` inlined in tail position and a desugar's
    /// `Expr::DoBlock` are pushed as scope frames but declare into the
    /// enclosing scope, so they leave it unchanged. Read by
    /// [`Self::record_block_decl`].
    pub decl_scope_depth: u32,
    /// One-shot: the next `push_dynamic_scope_lexical` enters a scope that
    /// does not own its declarations (see [`Self::decl_scope_depth`]).
    pub next_scope_decl_transparent: bool,
    /// Compiling the ordinary call behind a `ProtectRegion`: a `.protect`
    /// block literal in it gets no region of its own (ADR-15530 §3).
    in_protect_fallback: bool,
    /// Address of the expression whose value is only read where it stands, so
    /// that a container it may be is not seen (`Compiler::note_value_only`);
    /// 0 when there is none. Compared, never dereferenced.
    value_only_expr: usize,
    /// Address of the first statement of the loop whose values the running
    /// statement copies (`my @a = do for ... { ... }`), 0 for none
    /// ([`Self::copied_loop`]). Compared, never dereferenced.
    copied_loop_body: usize,
    /// The address of the arguments of the `flat` call in `$x = flat($x, 4)`,
    /// 0 for none: it reads the value of each ([`Self::note_copied_list`]).
    flat_into_own_argument: usize,
    /// One-shot, read with [`Self::next_scope_decl_transparent`]: that scope
    /// is a source block all the same, which `OUTER::` counts (the last
    /// `{ ... }` of a block or an `EVAL`).
    pub next_scope_is_source_block: bool,
    /// True while compiling the body of a real (non statement-modifier) loop:
    /// each iteration is a fresh block entry, so a bare expression-position
    /// `my @a` / `my %h` there must not reuse the previous iteration's
    /// container (see the `__do_decl_init` marker in `expr_block.rs`).
    pub in_real_loop_body: bool,
    /// Expression declarations inside a synthesized WhateverCode belong to the
    /// surrounding source block and therefore store through its captured slot.
    promoted_expr_decl_names: HashSet<String>,
    /// `@`/`%` names whose `my @a = <initializer>` / `our @a = ...` is being
    /// compiled right now (here or in an enclosing frame). A closure created by
    /// that initializer reads the declared container after the store, so
    /// `compute_upvalues` must not freeze it into a snapshot (#15387).
    decl_initializer_aggregates: Vec<String>,
    /// Inline scalar declarations currently compiled as call arguments need
    /// a lexical slot so their VarRef can identify a writable container.
    call_arg_decl_slots: HashSet<String>,
    /// The kind of package (`module`/`package`/`grammar`) whose body is
    /// currently being compiled, or `None` in the mainline. Used to raise
    /// X::Attribute::Package when a `has` attribute is declared in a
    /// module/package body (which cannot hold attributes).
    pub current_package_kind: Option<crate::ast::PackageKind>,
    /// The enclosing package name before closure mangling. Used for `$?PACKAGE`
    /// so that methods inside a class report the class name, not the internal
    /// closure package name.
    pub enclosing_package: Option<String>,
    tmp_counter: usize,
    dynamic_scope_all: bool,
    dynamic_scope_names: Option<std::collections::HashSet<String>>,
    /// User routines named like container listops that are visible in the
    /// current compiler lexical scope. Seeded by the sub-hoist pass so a call
    /// before its textual declaration resolves like Rakudo.
    user_listop_shadows: std::collections::HashSet<String>,
    /// Track dynamic variable accesses (names starting with '*') for the
    /// X::Dynamic::Postdeclaration check. Scoped to the CURRENT lexical block
    /// only (reset by `push_dynamic_scope_lexical`, restored by
    /// `pop_dynamic_scope_lexical` — same lifecycle as `my_vars_current_scope`):
    /// Raku only flags a `my $*x := ...` declaration as illegal when an EARLIER
    /// read of `$*x` appears directly in that SAME block, not when the read was
    /// in an enclosing or sibling scope (see `LexicalScopeSnapshot`).
    accessed_dynamic_vars: std::collections::HashSet<String>,
    /// The dynamics of the CURRENT lexical block that its entry declared
    /// ahead of their own declarations (`hoist_pending_dynamic_decls`) and
    /// whose declarations have not been compiled yet. A read of one still
    /// counts for the X::Dynamic::Postdeclaration check, as it did before the
    /// early declaration put the name in `local_map`. Same lifecycle as
    /// `accessed_dynamic_vars`.
    hoisted_dynamic_decls: std::collections::HashSet<String>,
    /// Number of enclosing `for`-loop blocks between the code currently being
    /// compiled and the enclosing routine. A `for` block is a distinct call
    /// frame in Raku (`callframe(0)` inside a `for` body is the block, the
    /// routine is one level up), so `callframe`/`caller` call sites capture this
    /// depth (as the hidden `__callframe_blocks` arg) and the runtime offsets the
    /// requested level by it. Reset to 0 for each nested routine (nested subs get
    /// a fresh `Compiler`). Only `for` blocks are counted: `while`/`loop`/`if`
    /// bodies are elided frames in Rakudo and unreliable to model.
    pub callframe_block_depth: u32,
    /// Whether we are compiling inside a routine (sub/method). `return` outside
    /// a routine must throw X::ControlFlow::Return instead of normal return.
    pub is_routine: bool,
    /// Whether the statement being compiled belongs to the routine's own
    /// block rather than to an inner block (#20539). Set for a routine body's
    /// top-level statements; a statement that opens a block clears it for
    /// what it contains, a statement modifier (`return if $x`) keeps it.
    pub routine_top_stmt: bool,
    /// Whether the statement being compiled belongs to a PRE or ENTER phaser
    /// of a routine's own body, which runs before the routine can take a
    /// `return`.
    pub(super) in_routine_entry_phaser: bool,
    /// The code is inside a block with a `when` or `default` block of its own,
    /// which an explicit `succeed` leaves from any statement
    /// (`Self::enter_when_block`).
    pub(super) in_when_block: bool,
    /// Whether the next phaser scope compiled is a routine's own body.
    pub(super) next_phaser_scope_is_routine: bool,
    /// Whether this routine has a definite return value other than `Nil`
    /// (`sub f(--> 42)`), so a `return` nested in an inner block must not be
    /// read as the routine's own bare `return` (#20539).
    pub definite_return_marks_nested: bool,
    /// Whether a compilation unit's tail value is discarded instead of being
    /// delivered through `$_` (`SetTopic`, the mainline/EVAL result
    /// convention). Set for a `gather` body: its value is its `take`s, and it
    /// runs in the env it captured from the enclosing scope, so a `SetTopic`
    /// there overwrote the enclosing `$_` with the body's last value.
    pub unit_tail_discards: bool,
    /// Whether a compilation unit's tail value stays on the VM stack as the
    /// unit's result instead of travelling through `$_`. Set for an `EVAL`
    /// unit, which runs in its caller's scope: delivering the tail through
    /// `$_` clobbered the caller's topic (`EVAL '$_ = "b"'` was undone by
    /// the tail `SetTopic`, and `EVAL '1 + 2'` replaced `$_` with `3`).
    pub unit_tail_on_stack: bool,
    /// Whether the unit is the fragment that runs a parse-time `BEGIN`
    /// (`Interpreter::run_parse_time_begin`): its tail `BEGIN` statement's
    /// value stays on the stack (with [`Self::unit_tail_on_stack`]).
    pub parse_time_begin_unit: bool,
    /// Whether a compilation unit's final expression or call statement is in
    /// sink context, like every other statement (#9766). Set for a program's
    /// mainline: Raku sinks its last statement, so an unhandled `Failure`
    /// throws, a failed `shell` dies and a user `sink` method runs. Unset for
    /// an `EVAL`, a REPL line and a routine body, whose tail is their value.
    pub unit_tail_sinks: bool,
    /// The next statement compiled ends a block that answers a value, or the
    /// body of a loop that does: what it drops is not sunk (#24815).
    /// `compile_stmt` takes the flag for its own statement.
    pub(super) unsunk_tail: bool,
    /// The block body this unit is compiled from ends in a loop, which a `Nil`
    /// the runtime appended follows: the block's answer.
    pub block_ends_in_loop: bool,
    /// [`Self::unsunk_tail`] of the statement being compiled.
    pub(super) stmt_unsunk: bool,
    /// The statement being compiled is `$c()` of `$c() for LIST`: the value of
    /// a variable that the call hands back is not sunk.
    pub(super) for_modifier_call: bool,
    /// Whether the unit is one statement of a class or role body. The body goes
    /// on after it, so a tail block or branch keeps a scope of its own: inlined
    /// as a unit's tail is, its `my $q` would write the body's `$q` (#23622).
    pub body_statement_unit: bool,
    /// That statement is a bare block, whose own declarations hide those of
    /// the class body (`body_block_names_here`).
    pub body_statement_is_block: bool,
    /// See `body_block_names_here`, for the code around this one.
    pub(super) body_block_names: std::collections::HashSet<String>,
    /// Those of `body_block_names` that an `EVAL` in this code can mean: they
    /// are in `CompiledCode::body_block_free` although the code names them
    /// nowhere.
    pub(super) evalled_block_names: std::collections::BTreeSet<String>,
    /// The scope of the `EVAL` on the left of the assignment being compiled
    /// (`EVAL($code) = 5`), until the op that makes the call is emitted.
    pub(super) assigned_eval_scope: Option<u32>,
    /// While the run-time half of a split package body compiles: how many
    /// scopes are open directly in it. Those opened further in are its blocks.
    split_body_scopes: Option<usize>,
    /// Those of the method compiled next, which was hoisted out of its block.
    next_method_block_names: std::collections::HashSet<String>,
    /// Whether the enclosing lexical scope contains a routine (sub/method).
    /// Used to decide whether `return` in a non-routine block should perform
    /// a non-local return (via CX::Return) or throw X::ControlFlow::Return.
    pub lexically_in_routine: bool,
    /// Names declared by the routines (method/sub bodies) enclosing the code
    /// being compiled; see `CompiledCode::routine_scoped_free`.
    pub routine_scoped_names: std::collections::HashSet<String>,
    /// The own level of the package body being compiled inline
    /// (`publish_slots_stmt_shadows`).
    package_body_level: Option<body_scans::PackageBodyLevel>,
    /// That body is the run-time part of one the BEGIN prologue split. The
    /// package store holds its variables already, though not their values, and
    /// keeps what a statement publishes.
    package_body_split: bool,
    /// The slots a declaration of this chunk took (`declare_local`).
    declared_slots: HashSet<u32>,
    /// The names this unit declares with `our` anywhere (`my_over_our.rs`);
    /// `None` until the unit's statements were scanned.
    unit_our_names: Option<std::sync::Arc<std::collections::HashSet<String>>>,
    /// The variables that this unit declares as constants alone.
    unit_constants: std::sync::Arc<std::collections::HashSet<String>>,
    /// Those of `unit_our_names` that mean an enclosing `my` in this body.
    my_over_our: std::collections::HashSet<String>,
    /// Those that mean the `our` while a `my` further out has the name too.
    our_over_my: std::collections::HashSet<String>,
    /// The number of scopes open around the type shell compiled now, and the
    /// package variables its code means ([`NestedTypeShell::ours`]): the shell
    /// does not have their declarations.
    ///
    /// [`NestedTypeShell::ours`]: crate::ast::NestedTypeShell::ours
    shell_ours: (usize, Vec<String>),
    /// Whether this is an `EVAL` unit that means variables as the code of its
    /// call does ([`Compiler::seed_eval_our_beside_my`]).
    eval_our_beside_my: bool,
    /// The variables of the package bodies around the current package's
    /// (`package_homes.rs`).
    package_homes: package_homes::PackageHomes,
    /// The current package's body, where this code is a routine or a closure
    /// in it with a compiler of its own.
    around_body: Option<std::rc::Rc<package_homes::AroundBody>>,
    /// The index in `local_scopes` of the current package's body.
    package_body_frame: Option<usize>,
    /// The package body being compiled, or one around it, stands in a block or
    /// a routine.
    package_in_block: bool,
    /// What the class body being compiled declares at its own level
    /// (`my_over_our.rs`).
    class_body_names: Option<my_over_our::ClassBodyNames>,
    /// The names a class body around this code declares both as a type and
    /// as a scalar (`type_beside_scalar.rs`).
    types_beside_scalars: std::collections::HashSet<String>,
    /// The types the class bodies around this code declare. The scope chain
    /// does not list them: each statement of such a body is its own chunk.
    class_body_types: class_body_types::ClassBodyTypes,
    /// ADR-0037 §2.3: set only for an EVAL unit whose `context => $ctx` named
    /// a routine that had already exited the dynamic call stack when the
    /// `EVAL` ran (decided once, at EVAL entry, by `builtin_eval`). Only
    /// meaningful together with `is_routine == false` — it makes the emitted
    /// `ReturnFromNonRoutine` throw `X::ControlFlow::Return` with
    /// `out-of-dynamic-scope` set and rakudo's fuller wording, instead of the
    /// plain "no routine at all" message, matching raku's dead-context
    /// probe (ADR-0037 §1.1(c)).
    pub eval_context_dead_routine: bool,
    /// Whether we are directly compiling the body statements of a plain
    /// `Stmt::Block` that emits `OpCode::BlockScope` (see the `Stmt::Block`
    /// arm in `stmt.rs`). That opcode snapshots `env` before the body and
    /// restores it after, dropping any new env key the body introduced — so
    /// a `my TYPE $x` declaration compiled while this flag is set can safely
    /// use the env-only `SetVarTypeScoped` opcode instead of the both-store
    /// `SetVarType`, exactly like inside a routine
    /// (`news/2026-09/type-constraint-global-side-table-retired.md`, issue
    /// 2 "Mainline blocks"). Set/restored narrowly around that one branch —
    /// the other `Stmt::Block` branches (implicit try, phaser scope,
    /// `LetBlock`, import scope) do not perform this env restore, so a `my`
    /// directly inside one of those keeps using the unscoped opcode; a
    /// plain block nested inside any of them still gets its own
    /// `BlockScope` and sets this flag again for its own body.
    ///
    /// Also set for the two other body kinds whose env the VM restores on exit,
    /// via `compile_block_local_branch` / `compile_scope_restored_loop_body`:
    /// an `if`/`unless`/`else` branch that declares a block-local `my`
    /// (`OpCode::BlockLocalScope`) and every loop body
    /// (`while`/`until`/C-style `loop`/`repeat`/`for`, whose opcodes bracket the
    /// body with `push_loop_local_scope`/`pop_loop_local_scope`). Both restore a
    /// declaration's `__mutsu_type::` metadata to its pre-body state — see
    /// `Interpreter::save_type_meta_for_scope_exit` — which is exactly the
    /// guarantee this flag stands for. Inside a routine these bodies were
    /// already scoped through `is_routine`/`lexically_in_routine`; the flag is
    /// what extends it to the same shapes at mainline.
    pub lexically_in_block: bool,
    /// The chunk is the body of a block that runs as a closure (`start { }`,
    /// `.map({ })`, `my $b = { }`), not of a routine: its statements are in a
    /// block although it opens no scope frame of its own.
    is_closure_block: bool,
    /// Whether this compiler compiles a closure body (a block or pointy block
    /// that runs as its own frame), or code nested in one. A named sub
    /// declared here has that frame, not the program scope, as its lexical
    /// outer (`CompiledCode::outer_is_unit`, ADR-12529 phase 3).
    pub in_closure_body: bool,
    /// Whether that closure takes parameters of its own (`-> $a { ... }`,
    /// `{ $^a }`), so that it has no `$_` parameter and `$_` is the variable of
    /// the code around it.
    pub topic_is_outer: bool,
    /// Whether the enclosing routine is a `method` (or submethod). A method
    /// always carries an implicit `*%_` / `*@_` slurpy, so the legacy argument
    /// variables `%_` / `@_` are valid lexicals throughout its body — including
    /// inside a nested `do {}` block that does not itself take a signature. A
    /// plain `sub` has no such implicit slurpy, so `%_` there only works as a
    /// per-block placeholder and may not appear in a nested signature-less block.
    pub lexically_in_method: bool,
    /// The code being compiled is the body of a method itself, not of a
    /// routine or block inside one.
    pub is_method_body: bool,
    /// The routine body compiled from here is a method's
    /// ([`Self::is_method_body`] of its own compiler).
    pub wraps_method_body: bool,
    /// Whether the current closure body is an ordinary nested block that must
    /// read an enclosing method's implicit `%_` instead of its own legacy
    /// placeholder. This is set only while compiling that closure and is
    /// resolved through the lexical `OUTERS::<%_>` path.
    pub capture_enclosing_method_named_args: bool,
    /// True while compiling a terminal subscript whose consumer settles its own
    /// writability from the element it receives — the RHS of a `:=`
    /// DECLARATION (`my \a := ...`, `my $x := ...`) and a `return-rw` operand —
    /// so the terminal index emits
    /// `IndexAutovivifyLazyTerminal { raw_list_elem: true }` and leaves an
    /// immutable `List`'s scalar element unpromoted (and hence immutable).
    raw_list_elem_terminal: bool,
    /// True only while compiling the statement operand of `do`. `WheneverScope`
    /// reads this to leave its Tap on the ordinary value stack.
    do_stmt_yields_value: bool,
    /// When true, Index expressions should emit IndexAutovivify instead of
    /// Index.  Set only during scalar `:=` bind VarDecl compilation so that
    /// `my $b := %h<foo><baz>` creates a HashEntryRef.
    scalar_bind_autovivify: bool,
    /// The last subscript read compiled: its `Index` op, and the op that reads
    /// the variable it subscripts.
    subscript_read: Option<(usize, usize)>,
    /// Set while a block-scoped `use` declares an imported variable
    /// (`bind_block_imported_vars`): where its bind source comes from.
    imported_var_source: Option<block_imported_vars::ImportedVarSource>,
    /// When true (alongside `scalar_bind_autovivify`), the next Index compiled is
    /// the TERMINAL element of the bind RHS (outermost subscript whose value is
    /// bound). A terminal index promotes even a container-valued (Array/Hash) leaf
    /// to a cell. Cleared while compiling the inner `target` so only the outermost
    /// index is terminal.
    bind_terminal: bool,
    /// The method call each temporary of `$o.m() OP= v` was bound to, for the
    /// store that assigns through the method (`expr_call_result`).
    call_result_methods: std::collections::HashMap<String, Expr>,
    /// The invocant temporaries of `$o.m ~~ s///` whose fallback form is being
    /// compiled (`expr_call_result`).
    subst_invocants: std::collections::HashMap<String, Expr>,
    /// What the source calls the key that each temporary holds
    /// (`note_subscript_key`).
    held_key_names: std::collections::HashMap<String, Symbol>,
    /// What the source calls the text of the `s///` that is compiled next, the
    /// left side of its `~~` (`Some(None)`: it has no name). `None`: the topic.
    subst_subject: Option<Option<Symbol>>,
    /// ADR-0059: when true we are compiling the operand of `return-rw`, i.e. an
    /// expression that denotes a *storage location* the routine is handing to
    /// its caller, not a value. Every subscript on the path to that location is
    /// therefore part of the lvalue chain and must yield the element's
    /// container: the top-level one (so `return-rw c<a>` returns the element
    /// cell) and any that appears as an ARGUMENT of a nested call
    /// (`return-rw in(container{@steps[0]}, @steps[1..*])` — Crane's recursive
    /// descent, where the argument must alias the real sub-container so the
    /// eventual leaf write lands in the caller's structure and each level
    /// autovivifies). Distinct from `scalar_bind_autovivify`, which must NOT
    /// change call-argument compilation (a call nested in a `:=` RHS keeps the
    /// ordinary `is rw` writeback machinery — see `bind_target_direct`).
    /// Cleared while compiling a closure body, which is a fresh routine.
    rw_return_operand: bool,
    /// ADR-0059 Slice 2: this compiler is compiling the body of an `is rw` /
    /// `is raw` routine, whose *bare tail expression* (no `return-rw`) denotes
    /// the storage location the routine hands its caller. The tail is then
    /// compiled exactly like a `return-rw` operand (`compile_return_rw_arg`),
    /// so `sub f() is rw { %h<k> }` returns the element's container and
    /// `sub f() is rw { $x }` returns `$x`'s cell. Set per routine body by
    /// `compile_sub_body_with_deprecation` / `compile_method_body` /
    /// the `is rw` anonymous-sub paths; a nested closure gets its own
    /// compiler with the flag off.
    rw_tail: bool,
    /// With `rw_tail`: only a subscript (or a ternary/`if` choosing between
    /// subscripts) denotes a container; every other tail is an ordinary value.
    /// A `.map` block's tail is such a tail (#16919).
    rw_tail_elems_only: bool,
    /// With `rw_tail_elems_only`: the plain `my` scalars the body declares at
    /// its top level, whose bare tail is the variable's container (a
    /// recompiled `.map` block, #17094).
    rw_tail_fresh_vars: std::collections::HashSet<String>,
    /// A plain Block / pointy block body (not a routine): its bare variable or
    /// subscript tail (`{ $x }`, `{ @a[0] }`, `{ $_ }`) is the container it
    /// denotes, as for an `is rw` routine, but no other tail shape is
    /// (an assignment, `if`/`given` branches and ternaries stay values).
    rw_tail_block: bool,
    /// With `rw_tail`: the default of a raw parameter, whose bare `$_` is the
    /// topic's container.
    raw_default_tail: bool,
    /// Set by a Block's subscript tail (`{ $h<k> }`) for that subscript's
    /// compile only: a plain variable receiver is read raw
    /// (`emit_bind_chain_raw_target`), so a deferred entry token or the cell of
    /// a variable still holding `Any` reaches `IndexTailElem` and the tail
    /// extends the location instead of reading `Any` (#17953).
    tail_raw_receiver: bool,
    /// How many `MarkSigillessBindSource` writability verdicts the code
    /// emitted so far leaves on the stack unpaired. `compile_stmt` notes the
    /// count before a declaration, so its `end_term_decl` knows whether this
    /// declaration left one, to pair with `MarkSigillessBind { from_stack }`.
    sigilless_bind_verdicts: usize,
    /// The plain (non-`rw`/`raw`/`copy`) scalar parameters of a Block body:
    /// a bare tail naming one reads its value (see [`Self::rw_tail_block`]).
    block_value_params: std::collections::HashSet<String>,
    /// The routine's or block's parameters whose bare read as the return
    /// value (the tail, or `return $k`) is a fresh read-only `Scalar`
    /// (`OpCode::ReadonlyParamCell`, #17094; see the
    /// `readonly_return_params` module).
    readonly_return_params: std::collections::HashSet<String>,
    /// Of [`Self::readonly_return_params`], those whose nominal type is a user
    /// type, with that type: their return is decided at run time
    /// (`OpCode::ReadonlyParamCellTyped`, #20065).
    readonly_return_param_types: std::collections::HashMap<String, String>,
    /// ADR-0059 Slice 2, extended to conditionals (#9060): set while compiling
    /// the value-position branches of an `if`/`elsif`/`else` that IS the tail
    /// of an `is rw` routine body. The taken branch's own tail expression is
    /// then what the routine returns, so it is compiled as a container
    /// (`compile_return_rw_arg`) exactly like a bare routine tail. Consumed
    /// (taken) by `compile_stmts_value` / `compile_if_value`, so it never
    /// leaks into a condition, a non-tail statement or a nested expression.
    rw_tail_branch: bool,
    /// ADR-0067's argument producer, relayed through an `Expr::ArrayLiteral`.
    ///
    /// `f($c.v) = 9` and `++f($c.v)` are rewritten by the parser into
    /// `__mutsu_assign_named_sub_lvalue("f", [ARGS], value)` — the real callee
    /// is a string *argument* and its arguments live inside a list literal, so
    /// the generic call-argument loop sees neither. This carries the real
    /// callee's name down to the list-literal element loop, which marks each
    /// accessor-shaped element with that callee and the element's own
    /// positional index. Read and cleared by `Expr::ArrayLiteral` at entry, so
    /// a nested list inside one of those arguments is not mistaken for the
    /// argument list.
    pending_rw_arg_list_callee: Option<String>,
    /// When true, the next `Expr::ArrayLiteral` compiled is the argument list
    /// of a parser-rewritten lvalue call (`$o.m($k, :d(0)) = v`,
    /// `f($k, :d(0)) = v`, `$code($k, :d(0)) = v`): a fat-arrow / colonpair element is a NAMED
    /// argument of the real callee, so it mints the named flavour (ADR-0021)
    /// as a call's own argument list would. Read and cleared at entry, like
    /// `pending_rw_arg_list_callee`.
    pending_named_arg_list: bool,
    /// When true, the next `Expr::ArrayLiteral` compiled is the argument list
    /// of `$code(...) = v`: a `$` variable in it is its Scalar whatever it
    /// holds, as for a named routine. Read and cleared at entry, like
    /// `pending_rw_arg_list_callee`.
    pending_code_arg_list: bool,
    /// When true, the *immediate* upcoming `compile_call_arg` call compiles a
    /// `:=` bind/rebind target (`my $x := @a[$i]`), not a genuine function-call
    /// argument. `compile_call_arg` reads this once at entry and clears it
    /// before any nested compilation, so a call nested inside the bind RHS
    /// (`my $x := f(@a[$i])`) still sees `false` for its own arguments and
    /// keeps the ordinary argument compile. A direct bind target wraps the
    /// subscript's promoted cell in a per-site `__mutsu_bind_index_ref_N`
    /// `VarRef`, so `SetLocal` sees a bind.
    bind_target_direct: bool,
    /// When true, the *immediate* upcoming `compile_call_arg` call compiles a
    /// genuine routine-call argument (`compile_named_callee_arg`), so a
    /// readonly parameter operand gets no container tag (#13782). One-shot,
    /// like `bind_target_direct`: a `:=` source compiled through
    /// `compile_call_arg` keeps its tag, which the binder reads to make the
    /// alias readonly.
    call_arg_direct: bool,
    /// The registration pass the next `SubDecl` this compiler lowers is for
    /// (set by the class-body hoist chunk, consumed by that declaration so a
    /// nested one is not affected).
    next_sub_decl_pass: crate::ast::DeclPass,
    /// The unit is one `sub` of a class body, which the body's own plan has
    /// hoisted already (`ClassBodyOp::ClassSub`): the unit does not hoist it
    /// again, so a hoist registration and an in-sequence one stay paired
    /// (`runtime::hoist_visibility`).
    unit_subs_prehoisted: bool,
    /// When true, a scalar root of the source indexed assignment in a nested
    /// indexed bind must be promoted to a shared container before its path is
    /// evaluated. Ordinary bind chains retain their deferred-local fast path.
    compile_nested_index_bind_source: bool,
    /// When true, `compile_call_arg`'s `MultiDimIndex` special case (which
    /// emits `MultiDimIndexBindRef` to promote the subscripted leaf/leaves to
    /// shared `ContainerRef` cells for a raw `\target` / `is rw` argument) is
    /// suppressed for the *immediate* upcoming argument; it compiles as a
    /// plain decontainerized read instead. Set only around the sole argument
    /// of the synthetic `__mutsu_list_assign_rhs` call the parser wraps a
    /// plain (non-`:=`) `my ($a, $b) = EXPR` list-assignment RHS in
    /// (`parser/stmt/decl/destructure.rs`): that call is a native value-only
    /// helper, not a user routine with a raw/`is rw` parameter, so its
    /// argument must never alias the source container. Without this, `my
    /// ($a, $b) = @set[DIM; $i, $j]` silently promoted `@set`'s leaves at
    /// positions `$i`/`$j` to cells as a side effect of a plain read; a later
    /// swap-via-slice-assignment on those same positions (`@set[DIM; $i, $j]
    /// = @set[DIM; $j, $i]`) then wrote each cell's *reference* into the
    /// other, producing a two-cell reference cycle instead of swapping their
    /// contents (issue #8552).
    suppress_multidim_bind_ref_arg: bool,
    /// ADR-0021 I2/I3: when true, the *immediate* upcoming `Expr::Binary{
    /// FatArrow}` compile (`compile_expr_binary`) mints the named-argument
    /// flavour (`OpCode::MakeNamedArg`) instead of the data-default
    /// (`OpCode::MakePair`). Set only around compiling a call/method
    /// argument that IS, at its top level, a bareword-keyed fat-arrow or
    /// colonpair (`is_named_arg_expr`'s `Binary` arm — the same shape
    /// `ContainerizePair` boundary erasure is skipped for, since the
    /// call-site syntax already marks it named). `compile_expr_binary` reads
    /// and clears this once at entry, before recursing into the key/value
    /// sub-expressions, so a Pair nested in the value (`f(a => (b => 1))`)
    /// does not inherit it — only the outermost, genuinely-named pair does.
    mint_named_pair: bool,
    /// One-shot: the block argument about to be compiled is the callback of a
    /// `.map`/`.grep` (method or listop form) whose source provably yields bare
    /// items, so its implicit `$_` aliases an immutable value. Set only around
    /// compiling that one argument; `compile_expr_anon_sub` reads and clears it
    /// at entry, so a block nested inside the callback does not inherit it.
    /// See [`crate::opcode::CompiledCode::immutable_topic`].
    pending_immutable_topic_block: bool,
    /// See [`crate::opcode::CompiledCode::topic_site_decided`].
    pending_topic_site_block: bool,
    /// See [`crate::opcode::CompiledCode::topic_by_item`].
    pending_topic_by_item_block: bool,
    /// See [`crate::opcode::CompiledCode::changes_mapped_array`].
    pending_changes_mapped_array: bool,
    /// One-shot: the declarator documentation of the anonymous sub or block
    /// about to be compiled. `compile_expr_anon_sub(_params)` takes it at
    /// entry and stores it on the closure's `CompiledCode`, so a block nested
    /// inside does not inherit it.
    pending_declarator_doc: crate::decl_doc::DocSlot,
    /// The source text of the WhateverCode closure about to be compiled
    /// (`Expr::WhateverCurry`'s second field); the closure takes it first.
    pending_wc_source: Option<String>,
    /// Each WhateverCode literal this body compiled to a `MakeLambda`, keyed
    /// by its `Expr::WhateverCurry` node's address: the templates a TRIR
    /// compile of the same body builds its capture-free closures from
    /// (ADR-20992 B.6).
    pub whatever_closure_sites: crate::trir_compile::WhateverSites,
    /// The variable the `my` declaration being compiled declares after its
    /// initializer: raku's pad holds it from the start of the statement, so a
    /// `MY::` read in the initializer lists it (`my @n = MY::.keys`, #15607).
    /// The second field is the index of the declaring scope in
    /// `full_scope_chain()`: only a `MY::` of that very scope lists it, not
    /// the `MY::` of a block nested in the initializer (`do { MY::.keys }`,
    /// #20875).
    decl_in_flight: Option<(String, usize)>,
    /// The literal key of the `MY::<key>` read being compiled: the pad
    /// description `emit_lexical_stash` builds lists only that entry (#9171).
    lexical_stash_key_filter: Option<String>,
    /// Variables declared as `constant` (no Scalar container).
    constant_vars: std::collections::HashSet<String>,
    /// Scalar variables `:=`-bound to a non-itemized value (no Scalar
    /// container), so `for $x` iterates the bound value's elements rather than
    /// treating `$x` as a single item. Populated when the bind RHS produces a
    /// non-itemized value (a list/constructor/method-call/container-var, or
    /// another already-non-itemized bound scalar). A bind to a plain itemized
    /// scalar (`my $x := $itemized`) inherits the item container and is NOT
    /// recorded. See `normalize_for_iterable`.
    noncontainer_bound_vars: std::collections::HashSet<String>,
    /// Scalars this routine declared as a fresh hash wrapper
    /// (`my $h := nqp::create(Hash)`), whose `$!storage` bind adopts the storage
    /// node (see `nqp_storage_adopt`).
    pub(super) nqp_fresh_hash_vars: std::collections::HashSet<String>,
    /// The enclosing compilers' [`Self::noncontainer_bound_vars`], handed down by
    /// `inherit_enclosing_scopes`: a routine or closure that reads such a
    /// variable as a free variable (`my $l := (1, 2, 3); sub f { for $l {...} }`)
    /// sees the same container-less binding the declaring scope does. Consulted
    /// only for a name this compiler has NOT declared itself (`local_map`), so a
    /// parameter or `my` of the same name in the child shadows it.
    enclosing_noncontainer_bound_vars: std::collections::HashSet<String>,
    /// `$` parameters of the routine being compiled that bind WITHOUT a Scalar
    /// container (`crate::vm::ScalarParamBind::Decont`, e.g. `Positional
    /// $x`), so `for $x` iterates and `my @a = $x` flattens the bound value.
    /// An `is raw` `$` parameter is here too: it binds the argument as passed,
    /// so the value's own itemization (a Scalar argument's item) decides.
    /// A body `my $x` re-declaration removes the name (see the `VarDecl` arm).
    decont_scalar_params: std::collections::HashSet<String>,
    /// `$` parameters whose class, role or subset decides at run time whether
    /// they bind without a Scalar (`ScalarParamBind::Nominal`), with the
    /// nominal type (see `for_param_source.rs`).
    nominal_scalar_params: std::collections::HashMap<String, String>,
    /// The [`Self::decont_scalar_params`] of the enclosing routines, for a
    /// name this compiler has not declared itself.
    enclosing_decont_scalar_params: std::collections::HashSet<String>,
    /// The same for [`Self::nominal_scalar_params`].
    enclosing_nominal_scalar_params: std::collections::HashMap<String, String>,
    /// The types in [`Self::rebindable_typed_params`] of the chunks around this
    /// one: `my Int $x := 3; my &c = { $x := V }` checks `V`.
    enclosing_rebindable_types: std::collections::HashMap<String, String>,
    /// READONLY `$` and `&` parameters of the routine being compiled (no `is rw` /
    /// `is raw` / `is copy`, not sigilless): a `return-rw`/`is rw` tail
    /// naming one hands back a value, not a container (#11108), and a call
    /// argument naming one is passed as a value, not tagged as a container
    /// an `is rw` parameter could bind (#13782). Any later binding that
    /// reaches the name's slot (a body `my`, an inline loop or block
    /// parameter, see `alloc_local`) removes the name.
    readonly_scalar_params: std::collections::HashSet<String>,
    /// The `is copy` and `is rw` `$` parameters of the routine being compiled
    /// that nothing rebinds: they are in a container for the whole body, so a
    /// closure that captures one may write it whoever calls the closure
    /// ([`Self::record_writable_free_scalars`]). A later binding of the name
    /// removes it, as for [`Self::readonly_scalar_params`].
    writable_scalar_params: std::collections::HashSet<String>,
    /// The enclosing routines' [`Self::writable_scalar_params`].
    enclosing_writable_scalar_params: std::collections::HashSet<String>,
    /// The slot of the slot-closed `given`/`with` topic `$_` now maps to, when
    /// that topic is read-only (ADR-19613): a bare `$_` argument is then passed
    /// as a value, as a readonly parameter is, so an `is rw` parameter refuses
    /// it (#20135).
    readonly_topic_slot: Option<u32>,
    /// The env-held `given`/`with` topic `$_` names is a literal value
    /// (`given 42`, `with 5`): a bare `$_` argument is passed as a value, so
    /// an `is rw` parameter refuses it (#20155). Closures see it through
    /// [`Self::enclosing_readonly_scalar_params`].
    readonly_env_topic: bool,
    /// The innermost topic loop goes over values in no container (`for 1, 2`):
    /// the slot of its `$_`, `Some(None)` for an env-held one. `None` = no
    /// such loop, or another topicalizer is nearer.
    bare_for_topic: Option<Option<u32>>,
    /// The sigilless source (`\obj`'s term key) a `with` temp was initialized
    /// from (`with obj { ... }`): the topicalizing `given` tags that source,
    /// so the topic aliases its container when it is bound to one (#20155).
    with_tmp_sources: std::collections::HashMap<String, String>,
    /// The name constant of the writable pointy parameter about to be declared,
    /// when its topic must hand over a container (`OpCode::GetGivenPointyTopic`).
    pointy_param_must_hold: Option<u32>,
    /// The `with` whose condition is being compiled binds a writable parameter
    /// to it: an element condition leaves its container in the temp.
    with_temp_holds_element: bool,
    /// The scalar names the compilation unit rebinds with `:=` anywhere
    /// ([`rebound_scalars::rebound_scalars`], scanned once per unit and shared
    /// by its nested compilers, each of which scans its own body when the unit
    /// as a whole cannot tell). A `my $x := <value>` declaration is readonly
    /// as a call argument only while nothing rebinds `$x` (ADR-19693 D2).
    rebound_scalars: std::sync::Arc<rebound_scalars::ReboundScalars>,
    /// The variables the unit's routines and closures write without declaring
    /// them ([`late_writes`]), scanned once per unit and shared with every
    /// nested compiler.
    unit_writes: std::sync::Arc<late_writes::UnitWrites>,
    /// How many loop bodies compiled as a block for an own `.map` enclose this
    /// code (`for_own_map`).
    own_map_depth: u8,
    /// The operands [`Self::expect_late_writes`] noted, by address, until they
    /// are compiled.
    late_cells: Vec<*const Expr>,
    /// The operands below a call that a later operand writes ([`late_hoists`]).
    late_hoists: Vec<late_hoists::HoistedOperand>,
    /// The plain declarations of this body that already stand ahead of its
    /// `FIRST` phasers, by name and place ([`Self::declare_ahead_of_first`]).
    declared_ahead: Vec<(String, u32)>,
    /// The enclosing routines' [`Self::readonly_scalar_params`], seen by a nested
    /// closure body: a captured readonly parameter stays one there (#14209).
    enclosing_readonly_scalar_params: std::collections::HashSet<String>,
    /// Subset of `constant_vars` whose declaring lexical block is still open.
    /// Constants are `our`-scoped (installed in the package), so once their
    /// declaring block has exited, their stale local slot must not be reused —
    /// such bare-word accesses fall back to GetBareWord (package/global lookup).
    /// A `constant $x` is `$x` here, which no bare word spells.
    constant_vars_in_scope: std::collections::HashSet<String>,
    /// The sigil-less constants declared so far, in blocks that ended too: an
    /// `our` constant keeps its run-time binding behind its block, where a type
    /// of the same spelling may be the one in scope ([`Self::type_outlives_constant`]).
    constants_declared: std::collections::HashSet<String>,
    /// Bare names whose innermost visible declaration is a lexical type
    /// (`my class`/`my role`/`my grammar`) that shadows a same-named
    /// sigil-less constant of an enclosing scope (#11517). A bareword in this
    /// set reads the type's lexical binding by name: `GetBareWord` would
    /// answer the outer constant's live term key first. Snapshotted per
    /// lexical block like `constant_vars_in_scope`, and handed to nested
    /// closure compilers by `inherit_enclosing_scopes`.
    lexical_type_shadows: std::collections::HashSet<String>,
    /// Those of [`Self::lexical_type_shadows`] that a term of an enclosing
    /// scope is spelled like (`constant A`): the term may still be bound where
    /// the type is read.
    types_over_terms: std::collections::HashSet<String>,
    /// The sigil-less bindings (`my \x`) and constants that a type or an enum
    /// key declared in an open block hides. Leaving the block brings them back.
    hidden_terms: Vec<(String, term_constants::HiddenTerm)>,
    /// Names a `use X` of this scope (the unit's own, or the enclosing block's)
    /// declares as the package `X`: a bareword `X` after it names that package,
    /// not a sigilless `\X` of an outer scope (#15806). A later `my \X` of the
    /// same scope drops the name again.
    use_declared_names: std::collections::HashSet<String>,
    /// True for an `EVAL`'d unit (`mark_as_eval_unit`).
    in_eval_unit: bool,
    /// This `EVAL` unit answers the value of its last statement, never a
    /// container: `$source.EVAL`, `EVALFILE`.
    pub eval_answers_value: bool,
    /// This code is compiled inside an `EVAL` unit, at any depth: its compiler
    /// does not see the declarations of the scope the `EVAL` runs in.
    in_eval_lineage: bool,
    /// The variables that the scopes around the `EVAL` of this unit declare,
    /// sorted. Empty where the call did not say which scopes those are.
    outside_eval_names: std::rc::Rc<[String]>,
    /// The variables of the blocks that the method being compiled, or the one
    /// around the code being compiled, was hoisted out of: an `EVAL` in it can
    /// name them.
    hoisted_from_names: std::rc::Rc<[String]>,
    /// `hoisted_from_names` of the next method body (`compile_method_body`).
    next_method_eval_names: std::rc::Rc<[String]>,
    /// Those that are routines, and no `&` variable.
    next_method_block_subs: Vec<Symbol>,
    /// The sigilless names a `use` in this frame bound to what the module
    /// exports (`bind_block_imported_vars`): fixed once the import ran.
    imported_terms: std::collections::HashSet<String>,
    /// The [`Self::imported_terms`] of the frames around this one that no
    /// frame in between re-binds as another sigilless name.
    enclosing_imported_terms: std::collections::HashSet<String>,
    /// Those of them that a `use` in a package body around this code bound,
    /// which are lexicals of that body.
    body_imported_terms: std::collections::HashSet<String>,
    /// Term names visible at the EVAL call site. A type the EVAL declares
    /// under one of these names must outrank the caller's term binding.
    eval_outer_term_names: std::collections::HashSet<String>,
    /// Bare names of the lexical types (`my class`/`my role`/`my grammar`)
    /// declared in this scope or an enclosing one. A method body's compiler
    /// reads them through `lexical_type_shadows`, so a method names such a
    /// type through its declaration-time capture rather than whatever its
    /// caller's env chain holds (#13014). Same lifecycle as
    /// `lexical_type_shadows`.
    lexical_types_in_scope: std::collections::HashSet<String>,
    /// Constants declared in the *current* lexical block only (reset on block
    /// entry). Declaring the same constant twice in one block is an
    /// X::Redeclaration; a shadowing declaration in an inner block is allowed.
    constant_vars_current_scope: std::collections::HashSet<String>,
    /// Plain `my` variable names declared in the *current* lexical block only
    /// (reset on block entry). Redeclaring an existing same-scope `my` variable
    /// *without* an explicit initializer (`my $f` / `my Int $f`) is a no-op in
    /// Raku — the variable keeps its current value (only a "Redeclaration of
    /// symbol" warning is emitted). A redeclaration *with* an initializer
    /// (`my $f = 10`) does run the assignment. Tracked here so the VarDecl
    /// compiler can suppress the reset for the bare-redeclaration case.
    my_vars_current_scope: std::collections::HashSet<String>,
    /// The `my role`s the current scope has declared so far: a further one of
    /// the name is a candidate of the same role, not a role of its own.
    lexical_roles_current_scope: std::collections::HashSet<(Symbol, bool)>,
    /// Names the current scope's own `my` declares by binding (`my $x := …`,
    /// `my \x = …`), which are not in `my_vars_current_scope`.
    bound_vars_current_scope: std::collections::HashSet<String>,
    /// Parameters a `my` of their own scope names again: a further `my` names
    /// them too, and none is in the two sets above.
    redeclared_params: std::collections::HashSet<String>,
    /// The part of `my_vars_current_scope` whose own declaration, written with
    /// no `:=`, has been compiled: a second `my` of the name in this scope is
    /// an assignment to that same variable.
    assigned_my_vars: std::collections::HashSet<String>,
    /// Names of fully-defined classes/roles declared in the *current* lexical
    /// block only (reset on block entry). Declaring the same class name twice in
    /// one scope is an X::Redeclaration ("Redeclaration of symbol 'A'"); a stub
    /// (`class A {...}`) followed by its real definition is NOT a redeclaration,
    /// and a same-named class in an inner block shadows rather than redeclares.
    class_names_current_scope: std::collections::HashSet<String>,
    /// The package-scoped types each class body declares, by the class's
    /// qualified name, with whether a role: an `augment` may not declare one
    /// again (#25020).
    augmentable_types: std::collections::HashMap<String, Vec<(Symbol, bool)>>,
    /// The kind each type name of the current lexical block was declared as,
    /// by enclosing package and name (`type_redeclaration.rs`).
    type_names_current_scope:
        std::collections::HashMap<(String, String), type_redeclaration::TypeDeclKind>,
    /// The subset of `class_names_current_scope` declared with `my`. A lexical
    /// class may shadow an outer package class with the same qualified source
    /// name, while two lexical declarations in one scope still redeclare.
    lexical_class_names_current_scope: std::collections::HashSet<String>,
    /// The declarations in the current scope whose source spelling was
    /// qualified. This allows a bare lexical declaration inside a package to
    /// shadow an earlier outer `class Pkg::Name`, the shape Rakudo permits.
    qualified_class_names_current_scope: std::collections::HashSet<String>,
    /// Names of constants declared in an *enclosing* compiler (i.e. visible at a
    /// nested closure's definition point). Propagated into child closure
    /// compilers (which otherwise start with empty constant state). Used ONLY to
    /// detect that a `constant X` inside the closure *shadows* an outer constant
    /// — a shadowing constant is purely lexical and must not clobber the outer
    /// constant's shared package store. This set is deliberately NOT consulted
    /// during bare-word resolution (that is `enclosing_term_constants`), so it
    /// cannot turn an outer-constant read into a GetLocal.
    outer_constant_names: std::collections::HashSet<String>,
    /// Names of the sigil-less constants visible in an enclosing scope of
    /// this nested routine or closure (handed down by
    /// `inherit_enclosing_scopes`). Consulted only by bare-word resolution
    /// ([`Compiler::reads_outer_term_constant`]), which reads such a constant
    /// as a captured by-name read of its term key.
    enclosing_term_constants: std::collections::HashSet<String>,
    /// Local names that are sigilless bindings (declared with `my \Foo = ...`
    /// or as a sigilless parameter).  BareWord resolution only uses GetLocal
    /// for names in this set; `$`-sigiled variables must not shadow type names.
    sigilless_locals: std::collections::HashSet<String>,
    /// The `SetTermMark { on: false }` ops of the readonly sigilless term
    /// declarations being compiled, innermost last, each with whether its
    /// initializer certainly produces a value; `end_term_decl` gives each the
    /// slot its declaration allocated (ADR-17376).
    pending_term_mark_clears: Vec<(usize, bool)>,
    /// Scalar parameters of the routine being compiled that rakudo binds
    /// straight to the (decontainerized) argument: a nominally typed, readonly
    /// one (`Int $x`, `Int :$x`, `Int $x?`). They own no `Scalar`, so `$x =:= Int`
    /// asks about the value itself (#16959).
    direct_bound_params: std::collections::HashSet<String>,
    /// Sigilless-binding names declared in an ENCLOSING compilation (the parent
    /// sub/block's `sigilless_locals`, transitively). A BareWord naming one of
    /// these — but not a local of the current frame — is a genuine lexical
    /// capture, so it is compiled as a by-name global read (recorded as a free
    /// variable and captured) rather than a plain `GetBareWord` that would
    /// degrade to the literal name string once the creating frame is gone
    /// (escaping closure / `.^add_method`).
    enclosing_sigilless: std::collections::HashSet<String>,
    /// Type captures (`::T` in a signature) of this frame and of the frames
    /// around it. A nested closure naming `T` reads the type its creating
    /// frame captured, exactly like a captured variable; resolved by name at
    /// call time it would read whatever same-named capture the CALLER has.
    type_capture_locals: std::collections::HashSet<String>,
    /// The type captures of the frames AROUND this one (see
    /// [`Self::type_capture_locals`], which holds this frame's own).
    enclosing_type_captures: std::collections::HashSet<String>,
    /// Local names visible in enclosing compiled frames. A same-named local
    /// declaration in this compiler shadows a captured binding even though the
    /// outer binding has no slot in this chunk. Shared with the enclosing
    /// compilers, not copied (`enclosing_names`).
    enclosing_local_names: enclosing_names::EnclosingNames,
    /// The routine is compiled on its own, away from the scopes it was
    /// declared in, so `enclosing_local_names` does not tell which names they
    /// declare. See [`Self::set_detached_from_scopes`].
    detached_from_scopes: bool,
    /// The `&name` variables of closed blocks whose name means a scope around
    /// this code since. A bare `name` is a call then, though nothing here says
    /// that a routine of the name exists.
    pub(super) closed_code_vars: HashSet<String>,
    /// What the statement of the `STATEMENT for LIST` being compiled declares.
    /// The loop body has a scope of its own here, but the names are those of
    /// the scope around the statement, and stay visible after it.
    pub(super) modified_statement_names: HashSet<String>,
    /// This code's `@_` is the implicit slurpy the parser synthesized for a
    /// block that reads it, not a declared one, and no read of it has been
    /// compiled yet. rakudo declares the implicit `@_` where it first reads
    /// one: a nested block before that point gets its own, a later one reads
    /// this code's.
    implicit_underscore: bool,
    /// The `given` compiled next binds its topic to the `@_` of its block
    /// (`given_with_own_args`).
    given_binds_args: bool,
    /// [`Self::implicit_underscore`] for `%_`.
    implicit_named_underscore: bool,
    /// The next closure body belongs to a pointy block, whose `*@_` / `*%_` is
    /// written out: taken by `compile_closure_body_of_kind`.
    next_body_is_pointy: bool,
    /// The scope of the next body is no block of the source: a lowering's wrap
    /// of a loop used as a term, or the statement of a modifier (`return $x if
    /// COND`). Taken by the body's compilation, as `next_body_is_pointy` is.
    next_body_wraps_construct: bool,
    /// One-shot: the scope entered next is that of a `for` modifier, which uses
    /// the `$/` around it (`own_match_var.rs`).
    next_body_shares_match_var: bool,
    /// Whether the body compiled next is that of a method whose signature does
    /// not write the `*%_` it has.
    next_body_has_method_hash: bool,
    /// Whether a routine without an `@_` of its own stands between this code
    /// and the scope that declares the `@_` it reads. The routine can run
    /// after that scope is left, so the read goes through a capture.
    enclosing_args_past_routine: bool,
    /// Whether the `%_` this code reads is declared around it, although no
    /// scope of this compilation frame says so: a method's, in a sub declared
    /// before the method reads it.
    outer_named_args: bool,
    /// `RoutineSpans::outer_args` of the declaration whose body is compiled
    /// next.
    next_body_outer_args: crate::ast::parsed::OuterArgs,
    /// The next sub body compiled is that of an `our` or exported sub in a
    /// block of a package body: it runs after the block, where the block's own
    /// routines are no longer registered, so it holds their bindings.
    next_body_escapes_block: bool,
    /// The signature compiled now is that of a named sub that holds no binding
    /// of the mainline's routines (`holds_hidden_lexsubs`): it calls them by
    /// name, as the sub's body does.
    signature_holds_none: bool,
    /// This is the body of such a sub: the subs in it take the bindings on.
    holds_block_routines: bool,
    /// [`Self::implicit_underscore`] of the nearest enclosing code that
    /// declares `@_`: a nested block's own `@_` read is then not that code's
    /// (#13990).
    enclosing_underscore_implicit: bool,
    /// [`Self::enclosing_underscore_implicit`] for `%_`.
    enclosing_named_underscore_implicit: bool,
    /// Parameters of the `for` loops whose bodies are being compiled, innermost
    /// last. A loop parameter without a local slot lives in `env` under its bare
    /// name, so [`Compiler::qualify_variable_name`] must not package-qualify it
    /// (`package P { for @a <-> $v { $v = 9 } }` wrote `$P::v`, losing the rw
    /// write-back).
    for_param_names: Vec<String>,
    /// Of each open `for` loop: how many scopes were open around it, and where
    /// its names start in `for_param_names`.
    for_param_scopes: Vec<(usize, usize)>,
    /// `&name` parameters (`&middleware`) a re-compile of a block body found
    /// already bound in env, with no slot in the fresh compiler
    /// (`seed_prebound_amp_params`).
    prebound_amp_params: Vec<String>,
    /// The operators `op` of every `&infix:<op>` lexical (a parameter or a
    /// `my &infix:<op>`) declared in this frame or one around it. Raku resolves
    /// an operator lexically, so `$a op $b` calls such a binding instead of the
    /// builtin; empty (the common case) keeps `compile_expr_binary` untouched
    /// (#16967).
    lexical_infix_ops: Vec<String>,
    /// Loop parameters of the `for` loops being compiled that live only in env
    /// by name (a single-parameter loop has no slot); a nested `my` of the same
    /// name shadows them, see [`Self::declare_local`].
    by_name_for_params: Vec<String>,
    /// Free variables (reads and writes) of each named sub declared inside a
    /// ROUTINE body that is lexically visible here, keyed by the sub's name.
    /// Such a sub resolves its free variables against the env live at call
    /// time rather than its declaring frame, so a closure in the same body
    /// that calls it must capture those variables itself, or a call made
    /// after the routine returned finds none of them (mutsu#9106). A call
    /// site folds the callee's entry into `nested_routine_free_reads` (see
    /// [`Compiler::fold_lexical_sub_free_vars`]). Inherited by every nested
    /// compiler, so the fold also reaches a sibling named sub that calls it,
    /// which makes the capture transitive.
    lexical_sub_free_vars: std::rc::Rc<std::collections::HashMap<Symbol, Vec<Symbol>>>,
    /// The subset of [`Compiler::lexical_sub_free_vars`] each sub (transitively)
    /// writes; folded at call sites into `nested_routine_free_writes`.
    lexical_sub_written_vars: std::rc::Rc<std::collections::HashMap<Symbol, Vec<Symbol>>>,
    /// Placeholder params (`^p` caret-form) an interpret-path caller has
    /// already bound in env before re-compiling this body — see
    /// `seed_prebound_placeholders`.
    pub(super) prebound_placeholder_params: std::collections::HashSet<String>,
    /// The parameters of the inline map/grep callback this chunk is the body
    /// of, `_` for an implicit topic: they hold values, so an "uninitialized
    /// value" warning does not name them (`numeric_operand_names.rs`).
    pub(super) inline_callback_params: std::collections::HashSet<String>,
    /// The chunk is the body of an inline map/grep callback on the implicit
    /// topic, which only what it is an element of names.
    pub(super) inline_callback_topic: bool,
    /// While compiling a `with`/`without` condition, replace the ordinary
    /// index read with `TagElementSource` so the topicalizing `given` can write
    /// back the element without evaluating an effectful index twice.
    with_element_source_capture: Option<(String, Vec<bool>, bool)>,
    /// The condition of the `with` whose block compiles next tagged its
    /// element, and that block's `given` is to consume the tag (or, when it
    /// binds no topic, to clear it: `topicless_with.rs`).
    with_element_tag_pending: bool,
    /// Set true immediately before compiling a *synthesized* `Stmt::Block`
    /// (an if/while/loop/control branch body the compiler wraps at compile time,
    /// not a genuine source `{ ... }`). The `Stmt::Block` arm consumes it to
    /// decide whether the resulting scope is a backtrace-visible callframe.
    synthetic_block_body: bool,
    /// Address of the `Stmt::Block` body a statement modifier (or a `while`)
    /// supplies its own value to — ADR-0048 D3/D6. See
    /// `Compiler::note_construct_body_block`, which records it, and
    /// `is_construct_body_block`, which the `Stmt::Block` arm consults to skip
    /// its zero-argument arity check for exactly that node.
    construct_body_block: Option<usize>,
    /// Set true immediately before the ONE NEXT `push_dynamic_scope_lexical`
    /// call recursively invoked to inline a `Stmt::SyntheticBlock`'s body (the
    /// parser's wrapper for a `:=`-bind declaration, e.g. `my $x := expr` ->
    /// `[MarkReadonly, VarDecl]`) via `compile_block_inline` in block-final
    /// (tail) position. A `SyntheticBlock` is never a genuine lexical scope —
    /// its direct (non-tail) dispatch (`Stmt::SyntheticBlock` in
    /// `compile_stmt`) inlines its statements with NO push/pop at all — so
    /// this flag tells that one push not to reset `accessed_dynamic_vars`:
    /// otherwise a dynamic-var read earlier in the SAME enclosing block would
    /// be lost right before the wrapped declaration's own
    /// X::Dynamic::Postdeclaration check runs, wrongly treating a genuine
    /// same-block postdeclaration as legal just because it happened to be the
    /// block's last statement. Consumed (reset to false) by
    /// `push_dynamic_scope_lexical`.
    next_dynamic_scope_inline_transparent: bool,
    /// Set true immediately before compiling a loop body that is a sole source
    /// `{ ... }` block (the `{ ... } for @xs` statement-modifier form). The
    /// `Stmt::Block` arm consumes it to skip the block's per-execution
    /// `ResetStateLocals`: that block is the loop's body, cloned once per loop
    /// statement, so its `state` persists across iterations — see
    /// `loop_body_is_sole_block`.
    suppress_loop_block_state_reset: bool,
    /// Set by the `Stmt::Block` arm just before calling `compile_try` for a
    /// genuine bare block that carries a `CATCH`/`CONTROL`. `compile_try`
    /// consumes it so the emitted `TryCatch` is marked as a bare-block
    /// callframe. Other `compile_try` callers (e.g. `try { }`) leave it false.
    next_try_is_bare_block: bool,
    /// Consumed one-shot: the next `CATCH`/`CONTROL` region leaves its lexical
    /// scope open, in `open_region_scope`, for the phaser scope around it.
    next_try_hands_over_scope: bool,
    open_region_scope: Option<helpers_dynamic::LexicalScopeSnapshot>,
    /// Set before an implicit try region that is the whole body of a block (a
    /// bare block, a branch), which then owns the routines and lexical types
    /// the body declares. A routine's or unit's body has a scope already.
    next_try_is_block: bool,
    /// Set before a phaser block scope that hoists its own routines
    /// ([`Self::compile_unhoisted_phaser_block`]).
    next_phaser_scope_hoists: bool,
    /// The next `try` region is the initializer of a scalar declaration
    /// (`my $x = try %*DYN`): a bare container read in its tail whose Failure it
    /// caught yields an undefined `Any`, not the Failure (rakudo; Red).
    next_try_decays_failure: bool,
    /// Line of the `Stmt::SetLine` marker last seen (the line attached to the ops
    /// emitted since; also the definition line of a block/sub compiled here).
    last_source_line: Option<i64>,
    /// The start offset of the statement the last `SetLine` marked, which
    /// names a declaration for `outer_frame_vars` (ADR-19959 §7.2).
    last_stmt_from: Option<u32>,
    /// The same of the member of a class body that is being compiled: the
    /// chunks of its defaults and constraints hold no `SetLine` of their own.
    member_stmt_from: std::cell::Cell<Option<u32>>,
    /// How many `BEGIN <expr>` sites with the same (package, line, body) identity
    /// this compilation has already emitted. Disambiguates two textually
    /// identical BEGINs on one line so they keep separate memo cells; see
    /// `begin_site_id`.
    begin_site_seq: std::collections::HashMap<u64, u32>,
    /// Same disambiguation as `begin_site_seq`, for `augment class` sites; see
    /// `augment_site_id`. A separate map so an augment site and an unrelated
    /// BEGIN that happened to hash to the same base never share a counter.
    augment_site_seq: std::collections::HashMap<u64, u32>,
    /// The current distribution context for $?DISTRIBUTION.
    pub current_distribution: Option<Value>,
    /// True while compiling a sub-expression whose VALUE is stored/returned/bound
    /// (an *escaping position*): assignment or `:=` RHS, `return`/`fail` operand,
    /// block/routine tail, or a literal element. A closure created while this is
    /// set has its value escape the creating frame, forcing a shared `ContainerRef`
    /// cell for the captured-and-mutated locals it closes over (escape analysis;
    /// see `CompiledCode::closure_escapes`). Default false = the conservative
    /// non-escaping (immediately-invoked) classification, so call arguments and
    /// control-construct blocks never over-box (the #2746 perf guard).
    escaping_position: bool,
    /// Set by the `Expr::CompoundAssign` arm when the target is a `$.attr`
    /// twigil, and consumed by the very next `compile_expr_assign`. A `$.attr`
    /// read-modify-write writes into an itemized copy of the accessor result,
    /// which for a non-`rw` scalar accessor is a throwaway -- see
    /// `OpCode::AssignExpr`'s flag, which this becomes.
    dot_twigil_rmw_assign: bool,
    /// Set for the assignment a consumer of plain values is about to compile
    /// (`assign_value_operand`), and consumed by the very next
    /// `compile_expr_assign`: nobody asks which variable its value is of.
    assign_value_only: bool,
    /// Set by the `Expr::CompoundAssign` arm for the `AssignExpr` its
    /// expansion emits: a read-modify-write, whose read-only refusal names
    /// an immutable binding's value (#18986).
    compound_assign_target: bool,
    /// Set while an `OP=` on an element compiles, until its first subscript:
    /// the read of that element.
    compound_element_read: bool,
    /// True while compiling the body of an `our`-scoped named sub. An `our sub` is
    /// installed into the package registry and stays callable after its declaring
    /// block exits, so the lexicals it reads/writes must be boxed into shared cells
    /// and persisted (see `CompiledCode::escaping_our_sub_captures`). Read in
    /// `compile_sub_body_with_deprecation` when contributing the sub's captures to
    /// the enclosing scope.
    pub compiling_our_sub: bool,
    /// True only for the outermost compilation unit (the mainline / a top-level
    /// EVAL). Used to detect placeholder variables (`$^x`, `@_`, ...) that appear
    /// outside any sub or block -> X::Placeholder::Mainline.
    pub is_mainline: bool,
    /// True when this compiler sees the whole lexical scope chain of the code
    /// it compiles: the program's own compilation unit and every sub, method
    /// and closure nested in it (handed down by `inherit_outer_code_var_names`).
    /// A fresh compiler that re-compiles a body out of context (an EVAL, an
    /// interpret-path fallback) leaves it false. Only then may a `&name` read
    /// be recorded as having no lexical binding in scope (`amp_scope`).
    pub lexical_scope_known: bool,
    /// Whoever reads the Pair this chunk ends with copies its value, so no Pair
    /// takes its value's container ([`Compiler::seed_copied_pairs`]).
    copied_pairs: bool,
    /// The address of the `$var` value expression of the `:$var` argument a
    /// `CallMethodMut` site is compiling right now, or 0. That one fat-arrow
    /// emits a lazy `MakeNamedArg` (#19384, `vm_lazy_named_args`); an address
    /// rather than a flag, so a Pair nested inside the argument never takes it.
    lazy_named_arg_value: usize,
    /// When set, an `ArrayLiteral` does NOT box its scalar-variable elements into
    /// aliasing `ContainerRef` cells (the List container-aliasing behavior). Set
    /// while compiling a `for`-loop's synthetic single-element iterable wrap
    /// (`for $a` -> `ArrayLiteral([$a])`): the loop already handles `is rw`
    /// write-back through its own `TagContainerRef` mechanism, so aliasing here
    /// would write the shared cell back into `$a` and create a self-referential
    /// `ContainerRef` cycle (infinite loop on the next read).
    suppress_list_var_alias: bool,
    /// The next list literal's `|@a` elements need no containers: the list is
    /// copied into an Array or Hash, or its `for` loop cannot write through
    /// them. Read and cleared by that literal.
    slip_elements_copied: bool,
    /// The next `|EXPR` is an argument of its own: a pair it slips becomes a
    /// named argument. Anywhere else the pair stays an item with its own key.
    /// Read and cleared by the `|`.
    slip_is_argument: bool,
    /// Set by `Stmt::Expr` for exactly one call, when the top-level statement
    /// expression is directly a list-assignment (`($a,$b) = ...;`, no `my`)
    /// whose own rvalue is unconditionally discarded by the `SinkPop` that
    /// follows. Consumed (and cleared) immediately inside the list-assignment
    /// handling in `expr_call.rs`, before any nested/chained sub-expression
    /// (e.g. the RHS, or a chained `($a,$b) = (($c,$d) = ...)`) is compiled —
    /// only the outermost call's own synthetic result-list construction is
    /// affected. When true, that construction is skipped entirely (a cheap
    /// `Nil` placeholder is pushed instead of the real
    /// `WrapVarRef`+`MakeArray` sequence): building the real aliased list
    /// would box each target back into a shared `ContainerRef` cell and write
    /// it into the flat `env`, purely to be popped and discarded — and worse,
    /// that stale cell corrupts the NEXT reader of the same (flat, unscoped)
    /// env key, since env is a single namespace shared across frames. See
    /// `todo/deep/sunk-list-reassign-leaks-containerref-into-shared-env.md`.
    sunk_list_assign_result: bool,
    /// How many `compile_expr` frames enclose the expression being compiled,
    /// counted from the nearest statement boundary. A statement-root
    /// expression (a `Stmt::Expr` compiled as a statement or as a block's
    /// tail) is compiled at depth 1; its operands are deeper. Only the `nqp::`
    /// loop forms read it (`nqp_forms.rs`): rakudo runs those as a plain loop
    /// yielding `Nil` at a statement root, but yields a lazy `Seq` of the body
    /// values when the loop is an operand (#9415). See
    /// [`Compiler::with_stmt_root`].
    expr_depth: u32,
    /// Constant-folding state (ADR-0006 §2.1), shared with every child compiler
    /// of this compilation unit so an operator declaration found while compiling
    /// a sub body disables folding for the whole unit.
    fold_ctx: std::sync::Arc<const_fold::FoldCtx>,
    /// True only for the compiler that owns `fold_ctx` (the unit-level one).
    /// Child compilers inherit the Arc and must not trigger the refold pass.
    fold_root: bool,
    /// The modules `use`d anywhere in this compilation unit, shared with every
    /// child compiler alongside `fold_ctx`. Drives the BEGIN-time preload
    /// prologue — see [`begin_use`].
    unit_use_ctx: std::sync::Arc<begin_use::UnitUseCtx>,
    /// Modules whose load this unit hoists to its head (GH-8201). Populated
    /// only on the second compile pass, from the first pass's record.
    begin_preloads: Vec<String>,
    /// Literal `use lib` specs replayed ahead of `begin_preloads` so a hoisted
    /// load resolves against the search path the unit sets up.
    begin_preload_lib_paths: Vec<String>,
    /// A module of `begin_preloads` that cannot be found refuses the unit
    /// ([`begin_use::search_path_is_known`]).
    begin_preloads_required: bool,
    /// Compile-time values of in-scope `constant`s whose initializer is itself a
    /// constant scalar (ADR-0006 §2.2). Reads of these compile to `LoadConst`
    /// instead of a package lookup, and an `if`/`unless` on one resolves its
    /// branch at compile time. Follows `constant_vars_in_scope`'s lifecycle: a
    /// constant leaving its declaring block stops being inlined (it is then an
    /// `our`-scoped package symbol again).
    constant_values: ValueMap,
    /// Same, for constants declared in an *enclosing* compiler — a sub body must
    /// still inline the file-level `constant DEBUG` it reads.
    outer_constant_values: ValueMap,
}

/// How [`Compiler::compile_phaser_block_scope`] should dispose of a
/// phaser-bearing block's trailing value.
pub(super) enum PhaserBlockResult {
    /// Leave the value on the VM stack for the caller to consume (an
    /// expression-context block, e.g. a `do { ... }` block or an `if`/`given`
    /// used as an expression).
    Push,
    /// Route the value through the topic register as this compiled unit's
    /// own implicit return value. Only safe when `stmts` is a fresh call
    /// frame's own body (a routine's compiled body) — that frame's topic
    /// register is its own, so this cannot leak into a caller's `$_`.
    ReturnViaTopic,
    /// Discard the value entirely, without touching the topic. Used for
    /// same-frame statement contexts (a bare `{ ... }` statement, an
    /// `if`/`given` body compiled as a statement) where the enclosing
    /// scope's live `$_` (e.g. a `given`'s topicalized value) must survive
    /// the body's own trailing statement.
    Discard,
}

impl Default for Compiler {
    fn default() -> Self {
        Self::new()
    }
}

impl Compiler {
    /// A fresh chunk, stamped with the revision it is compiled under.
    // Cost: O(1).
    fn new_chunk() -> CompiledCode {
        let mut code = CompiledCode::new();
        code.caller_topic_dynamic = Self::caller_topic_dynamic_now();
        code.blocks_own_match_var = Self::blocks_own_match_var_now();
        // A unit's mainline until a sub-compiler names the code it compiles
        // (`nest_static_info`, ADR-21159).
        code.static_info = Some(crate::static_code_info::StaticCodeInfo::unit());
        code
    }

    /// Whether `$_` is dynamic under the revision being compiled (6.c), so
    /// the chunk may read or assign a caller's `$_` through `CALLER::`
    /// (#18988).
    // Cost: O(1).
    fn caller_topic_dynamic_now() -> bool {
        compile_inputs::current_language_version_starts_with("6.c")
    }

    /// Whether a block has a `$/` of its own under the revision being compiled
    /// (6.e, `own_match_var`).
    // Cost: O(1).
    fn blocks_own_match_var_now() -> bool {
        compile_inputs::current_language_version_starts_with("6.e")
    }

    pub fn new() -> Self {
        decl_reset::note_compiler_created();
        Self {
            code: Self::new_chunk(),
            static_vessel: false,
            local_map: HashMap::new(),
            loop_exit_guards: Vec::new(),
            fatal_pragma_active: false,
            fatal_pragma_cancelled: false,
            fatalize_calls: false,
            origin_state_keys: Vec::new(),
            body_is_do_block: false,
            fatalize_exempt: Vec::new(),
            fatal_slice_indices: Vec::new(),
            lexical_import_chain: Vec::new(),
            package_import_mark: 0,
            import_region_chain: Vec::new(),
            lexical_set_decl_mark: HashMap::new(),
            lexical_set_scope: HashMap::new(),
            deferred_unit_sets: Vec::new(),
            module_unit_own_names: None,
            unit_set_line: HashMap::new(),
            unit_active_sets: HashSet::new(),
            variables_pragma: None,
            trir_routines: HashMap::new(),
            routine_answers: routine_answers::RoutineAnswers::default(),
            trir_forward: Default::default(),
            // Frame 0 = compilation-unit / routine top level; never popped.
            local_scopes: vec![std::rc::Rc::new(lex_scope::ScopeFrame::new())],
            import_scope_levels: Vec::new(),
            scope_routine_decls: Vec::new(),
            inherited_scope_routine_decls: Vec::new(),
            block_lexsub_decls: Vec::new(),
            hidden_lexsub_decls: Vec::new(),
            scope_multi_decls: Vec::new(),
            hidden_lexsub_level: None,
            scope_rule_decls: Vec::new(),
            lexical_rules: Vec::new(),
            block_lex_marks: Vec::new(),
            decl_transparent_levels: Vec::new(),
            unit_block_lexical_types: Default::default(),
            static_view_pending: Vec::new(),
            enclosing_lexsubs: Vec::new(),
            enclosing_rules: Vec::new(),
            registered_lexsubs: Vec::new(),
            type_body_routine_names: Vec::new(),
            type_body_subs: Vec::new(),
            type_body_import_hiders: Vec::new(),
            hidden_imports: Default::default(),
            outer_routine_names: Vec::new(),
            block_lexical_type_decls: Vec::new(),
            block_lexical_subset_decls: Vec::new(),
            enclosing_lexical_types: Vec::new(),
            top_level_is_block_body: false,
            pure_expression_unit: false,
            pending_scope_frame: None,
            pending_wc_source: None,
            whatever_closure_sites: Default::default(),
            retired_loop_param_slots: HashMap::new(),
            slots_before_state: HashMap::new(),
            static_half_amp: std::collections::HashSet::new(),
            prologue_ended: false,
            enclosing_scopes: Vec::new(),
            declaring_scopes: Vec::new(),
            type_body_scope: None,
            declared_body_terms: HashMap::new(),
            declared_body_types: HashMap::new(),
            runs_in_type_body: false,
            param_chunk_visible_amps: std::collections::HashSet::new(),
            eval_caller_vars: Default::default(),
            outer_write_names: Default::default(),
            keys_shared_ahead: Default::default(),
            later_keys_ruled_out: false,
            caller_scope_names: Default::default(),
            role_param_scope: None,
            in_role_body: false,
            in_role_code: false,
            role_type_param_names: Vec::new(),
            unit_root_scope: 0,
            enclosing_unit_root: 0,
            routine_body_extra_scopes: 0,
            unit_exports_routine: false,
            in_lexical_scope: false,
            lexical_dup_routines: HashSet::new(),
            hoisted_sub_plans: Vec::new(),
            hoisted_protos: Vec::new(),
            hoisted_type_shells: Vec::new(),
            deferred_type_shells: None,
            pending_type_shells: Vec::new(),
            slot_constants: Vec::new(),
            type_shells_after: 0,
            lexical_type_shells: Vec::new(),
            local_types: HashMap::new(),
            rebindable_typed_params: HashMap::new(),
            boxed_native_scalars: HashSet::new(),
            with_value_temps: HashSet::new(),
            bare_hidden_args: HashSet::new(),
            atomic_spelling: None,
            provably_bare_receiver_vars: HashSet::new(),
            native_rw_params: HashSet::new(),
            native_ro_params: HashSet::new(),
            compiled_functions: CompiledFns::default(),
            unit_block_lexicals: HashSet::new(),
            unit_reflective_sub_keys: Vec::new(),
            unit_top_sub_keys: Vec::new(),
            current_package: "GLOBAL".to_string(),
            in_unit_package: false,
            class_body_static_code_vars: HashSet::new(),
            class_body_our_code_vars: HashSet::new(),
            native_attributes: Default::default(),
            native_views: HashMap::new(),
            pending_callback_native: None,
            type_body_method_writes: None,
            type_body_constants: Default::default(),
            package_body_lexicals: HashSet::new(),
            package_own_lexicals: Default::default(),
            package_body_terms: HashSet::new(),
            enclosing_package_ours: HashSet::new(),
            package_runtime_our_names: None,
            eval_unit_lax: false,
            static_class: None,
            static_class_hidden: false,
            type_aliases: HashMap::new(),
            hoist_types_seen: Vec::new(),
            outer_type_aliases: HashMap::new(),
            block_decl_tracker: Vec::new(),
            decl_scope_depth: 0,
            in_real_loop_body: false,
            next_scope_decl_transparent: false,
            in_protect_fallback: false,
            value_only_expr: 0,
            copied_loop_body: 0,
            flat_into_own_argument: 0,
            next_scope_is_source_block: false,
            promoted_expr_decl_names: HashSet::new(),
            decl_initializer_aggregates: Vec::new(),
            call_arg_decl_slots: HashSet::new(),
            current_package_kind: None,
            enclosing_package: None,
            tmp_counter: 0,
            dynamic_scope_all: false,
            dynamic_scope_names: None,
            user_listop_shadows: std::collections::HashSet::new(),
            accessed_dynamic_vars: std::collections::HashSet::new(),
            hoisted_dynamic_decls: std::collections::HashSet::new(),
            callframe_block_depth: 0,
            is_routine: false,
            routine_top_stmt: false,
            in_routine_entry_phaser: false,
            in_when_block: false,
            next_phaser_scope_is_routine: false,
            definite_return_marks_nested: false,
            unit_tail_discards: false,
            unit_tail_on_stack: false,
            parse_time_begin_unit: false,
            unit_tail_sinks: false,
            unsunk_tail: false,
            block_ends_in_loop: false,
            stmt_unsunk: false,
            for_modifier_call: false,
            body_statement_unit: false,
            body_statement_is_block: false,
            body_block_names: std::collections::HashSet::new(),
            evalled_block_names: std::collections::BTreeSet::new(),
            assigned_eval_scope: None,
            split_body_scopes: None,
            next_method_block_names: std::collections::HashSet::new(),
            in_closure_body: false,
            topic_is_outer: false,
            lexically_in_routine: false,
            routine_scoped_names: std::collections::HashSet::new(),
            package_body_level: None,
            package_body_split: false,
            declared_slots: HashSet::new(),
            unit_our_names: None,
            unit_constants: Default::default(),
            my_over_our: Default::default(),
            our_over_my: Default::default(),
            shell_ours: Default::default(),
            eval_our_beside_my: false,
            package_homes: None,
            around_body: None,
            package_body_frame: None,
            package_in_block: false,
            class_body_names: None,
            types_beside_scalars: Default::default(),
            class_body_types: Default::default(),
            eval_context_dead_routine: false,
            lexically_in_block: false,
            is_closure_block: false,
            lexically_in_method: false,
            is_method_body: false,
            wraps_method_body: false,
            capture_enclosing_method_named_args: false,
            raw_list_elem_terminal: false,
            do_stmt_yields_value: false,
            scalar_bind_autovivify: false,
            subscript_read: None,
            imported_var_source: None,
            bind_terminal: false,
            call_result_methods: Default::default(),
            subst_invocants: Default::default(),
            held_key_names: Default::default(),
            subst_subject: None,
            rw_return_operand: false,
            rw_tail: false,
            rw_tail_elems_only: false,
            rw_tail_fresh_vars: std::collections::HashSet::new(),
            rw_tail_block: false,
            raw_default_tail: false,
            tail_raw_receiver: false,
            sigilless_bind_verdicts: 0,
            block_value_params: std::collections::HashSet::new(),
            readonly_return_params: std::collections::HashSet::new(),
            readonly_return_param_types: std::collections::HashMap::new(),
            rw_tail_branch: false,
            pending_rw_arg_list_callee: None,
            pending_code_arg_list: false,
            pending_named_arg_list: false,
            bind_target_direct: false,
            call_arg_direct: false,
            next_sub_decl_pass: crate::ast::DeclPass::default(),
            unit_subs_prehoisted: false,
            compile_nested_index_bind_source: false,
            suppress_multidim_bind_ref_arg: false,
            mint_named_pair: false,
            pending_immutable_topic_block: false,
            pending_topic_site_block: false,
            pending_topic_by_item_block: false,
            pending_changes_mapped_array: false,
            pending_declarator_doc: Default::default(),
            decl_in_flight: None,
            lexical_stash_key_filter: None,
            constant_vars: std::collections::HashSet::new(),
            noncontainer_bound_vars: std::collections::HashSet::new(),
            nqp_fresh_hash_vars: std::collections::HashSet::new(),
            enclosing_noncontainer_bound_vars: std::collections::HashSet::new(),
            decont_scalar_params: std::collections::HashSet::new(),
            nominal_scalar_params: std::collections::HashMap::new(),
            enclosing_decont_scalar_params: std::collections::HashSet::new(),
            enclosing_nominal_scalar_params: std::collections::HashMap::new(),
            enclosing_rebindable_types: std::collections::HashMap::new(),
            readonly_scalar_params: std::collections::HashSet::new(),
            writable_scalar_params: std::collections::HashSet::new(),
            enclosing_writable_scalar_params: std::collections::HashSet::new(),
            readonly_topic_slot: None,
            readonly_env_topic: false,
            bare_for_topic: None,
            with_tmp_sources: std::collections::HashMap::new(),
            pointy_param_must_hold: None,
            with_temp_holds_element: false,
            rebound_scalars: Default::default(),
            unit_writes: Default::default(),
            own_map_depth: 0,
            late_cells: Vec::new(),
            late_hoists: Vec::new(),
            declared_ahead: Vec::new(),
            enclosing_readonly_scalar_params: std::collections::HashSet::new(),
            constant_vars_in_scope: std::collections::HashSet::new(),
            constants_declared: std::collections::HashSet::new(),
            lexical_type_shadows: std::collections::HashSet::new(),
            types_over_terms: std::collections::HashSet::new(),
            hidden_terms: Vec::new(),
            use_declared_names: std::collections::HashSet::new(),
            in_eval_unit: false,
            eval_answers_value: false,
            in_eval_lineage: false,
            outside_eval_names: std::rc::Rc::from([]),
            hoisted_from_names: std::rc::Rc::from([]),
            next_method_eval_names: std::rc::Rc::from([]),
            next_method_block_subs: Vec::new(),
            imported_terms: std::collections::HashSet::new(),
            enclosing_imported_terms: std::collections::HashSet::new(),
            body_imported_terms: std::collections::HashSet::new(),
            eval_outer_term_names: std::collections::HashSet::new(),
            lexical_types_in_scope: std::collections::HashSet::new(),
            constant_vars_current_scope: std::collections::HashSet::new(),
            my_vars_current_scope: std::collections::HashSet::new(),
            lexical_roles_current_scope: std::collections::HashSet::new(),
            bound_vars_current_scope: std::collections::HashSet::new(),
            redeclared_params: std::collections::HashSet::new(),
            assigned_my_vars: std::collections::HashSet::new(),
            class_names_current_scope: std::collections::HashSet::new(),
            type_names_current_scope: std::collections::HashMap::new(),
            augmentable_types: std::collections::HashMap::new(),
            lexical_class_names_current_scope: std::collections::HashSet::new(),
            qualified_class_names_current_scope: std::collections::HashSet::new(),
            outer_constant_names: std::collections::HashSet::new(),
            enclosing_term_constants: std::collections::HashSet::new(),
            sigilless_locals: std::collections::HashSet::new(),
            pending_term_mark_clears: Vec::new(),
            direct_bound_params: std::collections::HashSet::new(),
            enclosing_sigilless: std::collections::HashSet::new(),
            type_capture_locals: std::collections::HashSet::new(),
            enclosing_type_captures: std::collections::HashSet::new(),
            enclosing_local_names: enclosing_names::EnclosingNames::default(),
            detached_from_scopes: false,
            closed_code_vars: HashSet::new(),
            modified_statement_names: HashSet::new(),
            implicit_underscore: false,
            given_binds_args: false,
            implicit_named_underscore: false,
            next_body_is_pointy: false,
            next_body_wraps_construct: false,
            next_body_shares_match_var: false,
            next_body_has_method_hash: false,
            enclosing_args_past_routine: false,
            outer_named_args: false,
            next_body_outer_args: Default::default(),
            next_body_escapes_block: false,
            signature_holds_none: false,
            holds_block_routines: false,
            enclosing_underscore_implicit: false,
            enclosing_named_underscore_implicit: false,
            for_param_names: Vec::new(),
            for_param_scopes: Vec::new(),
            prebound_amp_params: Vec::new(),
            lexical_infix_ops: Vec::new(),
            by_name_for_params: Vec::new(),
            lexical_sub_free_vars: Default::default(),
            lexical_sub_written_vars: Default::default(),
            prebound_placeholder_params: std::collections::HashSet::new(),
            inline_callback_params: std::collections::HashSet::new(),
            inline_callback_topic: false,
            with_element_source_capture: None,
            with_element_tag_pending: false,
            last_source_line: None,
            last_stmt_from: None,
            member_stmt_from: std::cell::Cell::new(None),
            begin_site_seq: std::collections::HashMap::new(),
            augment_site_seq: std::collections::HashMap::new(),
            current_distribution: None,
            escaping_position: false,
            dot_twigil_rmw_assign: false,
            assign_value_only: false,
            compound_assign_target: false,
            compound_element_read: false,
            compiling_our_sub: false,
            is_mainline: false,
            lexical_scope_known: false,
            copied_pairs: false,
            lazy_named_arg_value: 0,
            suppress_list_var_alias: false,
            slip_elements_copied: false,
            slip_is_argument: false,
            sunk_list_assign_result: false,
            expr_depth: 0,
            synthetic_block_body: false,
            construct_body_block: None,
            next_dynamic_scope_inline_transparent: false,
            suppress_loop_block_state_reset: false,
            next_try_is_bare_block: false,
            next_try_hands_over_scope: false,
            open_region_scope: None,
            next_try_is_block: false,
            next_phaser_scope_hoists: false,
            next_try_decays_failure: false,
            fold_ctx: std::sync::Arc::new(const_fold::FoldCtx::enabled()),
            fold_root: true,
            unit_use_ctx: std::sync::Arc::new(begin_use::UnitUseCtx::default()),
            begin_preloads: Vec::new(),
            begin_preload_lib_paths: Vec::new(),
            begin_preloads_required: false,
            constant_values: ValueMap::default(),
            outer_constant_values: ValueMap::default(),
        }
    }

    /// Resolve a constant type alias for compiler decisions that depend on the
    /// representation of the type. Keep an optional definedness smiley on the
    /// resolved target; runtime checks still receive the original alias. `L` of
    /// `L[Int]` is resolved too.
    // Cost: O(n + a), n = length of the constraint, a = length of the alias
    // chain, at most 16.
    pub(super) fn resolve_type_alias_constraint(&self, constraint: &str) -> String {
        let (base, suffix) = [":D", ":U", ":_"]
            .iter()
            .find_map(|smiley| constraint.strip_suffix(smiley).map(|base| (base, *smiley)))
            .unwrap_or((constraint, ""));
        if let Some((generic, _)) = base.split_once('[') {
            let target = self.resolve_type_alias_constraint(generic);
            return match target == generic {
                true => constraint.to_string(),
                false => target + &constraint[generic.len()..],
            };
        }
        let mut current = base.to_string();
        for _ in 0..16 {
            let Some(target) = self
                .type_aliases
                .get(&current)
                .or_else(|| self.outer_type_aliases.get(&current))
            else {
                break;
            };
            if target == &current {
                break;
            }
            current = target.clone();
        }
        if current == base {
            constraint.to_string()
        } else {
            format!("{current}{suffix}")
        }
    }

    /// Run `f` with the escaping-position flag set to `escaping`, restoring the
    /// previous value afterward. Used to mark which syntactic positions cause a
    /// closure created within them to escape its frame (see `escaping_position`).
    pub(super) fn with_escape<R>(&mut self, escaping: bool, f: impl FnOnce(&mut Self) -> R) -> R {
        let saved = self.escaping_position;
        self.escaping_position = escaping;
        let r = f(self);
        self.escaping_position = saved;
        r
    }

    pub fn set_current_package(&mut self, package: String) {
        self.current_package = package;
    }

    /// The real (non-synthetic) package a `RegisterDecl`/`RegisterSub` op
    /// compiled from this code will see as the interpreter's runtime
    /// `current_package()`. Mirrors `qualified_class_decl_name`'s shared rule
    /// (ADR-0019 D3-8d): inside a synthetic STATE-SCOPE pseudo-package
    /// (`current_package` containing `::&`, assigned to every closure/sub
    /// body purely for `state`-variable key uniqueness — see
    /// `compile_sub_body`/`compile_closure_body`), `current_package` does NOT
    /// track the runtime package at all — a bare block/closure/sub body never
    /// itself pushes its own mangled name as the interpreter's current
    /// package (only an explicit `class`/`package`/`module`/`unit` bracketing
    /// does, always setting `current_package` directly to the real name).
    /// `self.enclosing_package` (captured before the state-scope override,
    /// propagated unchanged through arbitrarily deep closure/sub nesting) IS
    /// the runtime package in that case.
    ///
    /// A `sub` declared directly inside a closure/block body used the
    /// synthetic name uncorrected as the package component of its
    /// `compiled_fns` key (`compile_sub_body_with_deprecation`), which no
    /// runtime lookup that reconstructs candidate keys from the ACTUAL
    /// runtime package (`Interpreter::bare_name_packages`,
    /// `find_compiled_function`) could ever match — forcing every call to
    /// fall through the slow resolution ladder instead of the cached
    /// compiled-function fast path
    /// (`news/2026-08/nested-sub-in-block-otf-recompile-fixed.md`).
    /// The package `$?PACKAGE` names in the code being compiled, as a
    /// symbol for [`CompiledCode::package`](crate::opcode::CompiledCode).
    // Cost: O(|name|), one intern.
    pub fn compile_time_package_sym(&self) -> crate::symbol::Symbol {
        crate::symbol::Symbol::intern(
            self.enclosing_package
                .as_deref()
                .unwrap_or(&self.current_package),
        )
    }

    pub fn runtime_current_package(&self) -> &str {
        if self.current_package.contains("::&") {
            self.enclosing_package
                .as_deref()
                .unwrap_or(&self.current_package)
        } else {
            &self.current_package
        }
    }

    pub fn qualify_package_name(&self, name: &str) -> String {
        // `GLOBAL` is the implicit root namespace: `package GLOBAL::X::Y` declares
        // `X::Y` absolutely, regardless of the enclosing package. Strip the leading
        // `GLOBAL::` and do NOT prepend the current package (otherwise a nested
        // `package GLOBAL::X::DBIish` inside `unit class DBIish` would wrongly
        // become `DBIish::X::DBIish`).
        if let Some(absolute) = name.strip_prefix("GLOBAL::") {
            return absolute.to_string();
        }
        // Inside a routine `current_package` is the routine's mangled state
        // scope (`Q::&f/0`); a package declared there is `our`-scoped in the
        // package the routine was declared in (`Q::R`, #18480).
        let package = if self.current_package.contains("::&") {
            self.enclosing_package.as_deref().unwrap_or("GLOBAL")
        } else {
            self.current_package.as_str()
        };
        if package == "GLOBAL" || package.contains("::&") {
            name.to_string()
        } else {
            format!("{package}::{name}")
        }
    }

    /// Whether `@name := expr` or `%name := expr` binds the name to the value held in a Scalar
    /// container rather than aliasing that container: the RHS is a `$`
    /// variable or a single array element (`@a[0]`, `@a[*-1]`). The `@` name
    /// then holds the Array itself, so a later `$s = [..]` / `@a[0] = [..]`
    /// replaces the container's content without touching `@name`, and
    /// `@a[0] =:= @name` is False (rakudo). A slice (`@a[1,2]`) and an index
    /// whose arity is only known at run time keep the element-aliasing route.
    fn aggregate_bind_takes_item_value(name: &str, expr: &Expr) -> bool {
        if !name.starts_with(['@', '%']) {
            return false;
        }
        match expr {
            Expr::Var(var) => !var.starts_with(['@', '%', '&']),
            Expr::Index {
                index,
                is_positional: true,
                ..
            } => match index.as_ref() {
                Expr::Literal(v) => matches!(v.view(), crate::ast::LitView::Int(_)),
                Expr::WhateverCurry(inner, ..) => matches!(
                    inner.as_ref(),
                    Expr::Binary { left, op: crate::token_kind::TokenKind::Minus, right, .. }
                        if matches!(left.as_ref(), Expr::WhateverArg)
                            && matches!(right.as_ref(), Expr::Literal(v)
                                if matches!(v.view(), crate::ast::LitView::Int(_)))
                ),
                _ => false,
            },
            _ => false,
        }
    }

    fn is_simple_var_expr(expr: &Expr) -> bool {
        matches!(
            expr,
            Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_) | Expr::CodeVar(_)
        )
    }

    pub fn qualify_variable_name(&self, name: &str) -> String {
        if let Some(lexical) = self.written_lexical_var(name) {
            return lexical;
        }
        if self.current_package.contains("::&") {
            // Sub/method state scopes use package-like names (e.g. GLOBAL::&foo/1)
            // that should not be used to qualify runtime variable access.
            return name.to_string();
        }
        // A term key (`runtime::term_names`, #9962) is a lexical binding,
        // never a package variable.
        if self.current_package == "GLOBAL"
            || name.contains("::")
            || name.starts_with(crate::term_names::TERM_PREFIX)
            || self.for_param_names.iter().any(|p| p == name)
            || self.package_body_lexicals.contains(name)
            // A class body's `my &t` is a lexical too: `&t = ...` in a later
            // body statement assigns it, not `&S::t` (#19143).
            || self.class_body_static_code_vars.contains(name)
            || self
                .package_runtime_our_names
                .as_ref()
                .is_some_and(|ours| !ours.contains(name))
        {
            return name.to_string();
        }
        if name.is_empty() {
            return name.to_string();
        }
        let first = name.chars().next().unwrap();
        if matches!(first, '_' | '/' | '!' | '?' | '*' | '.' | '=') {
            return name.to_string();
        }
        // Positional capture variables ($0, $1, ...) are never qualified
        if first.is_ascii_digit() && name.chars().all(|c| c.is_ascii_digit()) {
            return name.to_string();
        }
        if let Some(sigil) = name.chars().next()
            && matches!(sigil, '$' | '@' | '%' | '&')
            && name.len() > 1
        {
            // A twigil immediately after the sigil marks a non-package variable:
            // dynamic (`@*ARGS`, `$*OUT`), compile-time (`$?FILE`), attribute
            // (`$!x`, `$.y`), etc. These must NOT be package-qualified (e.g. an
            // `@*ARGS = ...` inside `package Zef::CLI` must stay `@*ARGS`, not
            // become `@Zef::CLI::*ARGS`). Mirrors the sigilless twigil check above.
            let twigil = name[1..].chars().next();
            if matches!(twigil, Some('_' | '/' | '!' | '?' | '*' | '.' | '=')) {
                return name.to_string();
            }
            return format!("{sigil}{}::{}", self.current_package, &name[1..]);
        }
        format!("{}::{}", self.current_package, name)
    }

    /// Like [`Self::qualify_variable_name`], but for an `our`-DECLARATION's own
    /// storage key specifically (`OpCode::DeclareOurScalar`'s `qualified_idx`,
    /// and the equivalent two-store `our` sequence) — NOT for general bareword
    /// resolution.
    ///
    /// Sub/method/closure bodies compile with `current_package` overwritten by a
    /// synthetic state-scope pseudo-package (e.g. `Pkg::&foo/1`) purely for
    /// `state`-variable key uniqueness (`compile_sub_body`/`compile_closure_body`).
    /// `qualify_variable_name` deliberately bails out to the BARE name whenever it
    /// sees that pseudo-package, because most of its callers use the bare-name
    /// fallback as a GetGlobal lookup for a free/captured lexical that lives in
    /// `env` under its bare name (not a real package variable) — qualifying those
    /// against `enclosing_package` would misdirect every closure-captured-variable
    /// read to a nonexistent package-qualified key
    /// (`t/qualified-sub-captured-var-writeback-coherence.t` and ~80 other files
    /// regressed when this was tried as a change to `qualify_variable_name`
    /// itself).
    ///
    /// An `our` DECLARATION is different: it is unambiguously a package variable,
    /// and `self.enclosing_package` — captured before the state-scope override and
    /// propagated unchanged through arbitrarily deep sub/method/closure nesting —
    /// IS the real declaring package (mirrors `Compiler::runtime_current_package`).
    /// Qualifying the declaration's own storage key against that (instead of the
    /// bare name) is what makes `our $x = ...;` inside ANY sub/method/closure/regex-
    /// token body actually write through to `$Pkg::x`, not just a same-named local.
    pub fn qualify_our_variable_name(&self, name: &str) -> String {
        // A `my` of the package's body, a loop parameter or another lexical of
        // the name says nothing about where the package variable lives
        // (`class C { my $q; { our $q = 5 } }`, #23622).
        let pkg = if self.current_package.contains("::&") {
            self.enclosing_package
                .as_deref()
                .unwrap_or(&self.current_package)
        } else if name.starts_with(crate::term_names::TERM_PREFIX) {
            return name.to_string();
        } else {
            &self.current_package
        };
        if pkg == "GLOBAL" || name.contains("::") || name.is_empty() {
            return name.to_string();
        }
        let first = name.chars().next().unwrap();
        if matches!(first, '_' | '/' | '!' | '?' | '*' | '.' | '=')
            || (first.is_ascii_digit() && name.chars().all(|c| c.is_ascii_digit()))
        {
            return name.to_string();
        }
        if matches!(first, '$' | '@' | '%' | '&') && name.len() > 1 {
            let twigil = name[1..].chars().next();
            if matches!(twigil, Some('_' | '/' | '!' | '?' | '*' | '.' | '=')) {
                return name.to_string();
            }
            return format!("{first}{pkg}::{}", &name[1..]);
        }
        format!("{pkg}::{name}")
    }

    /// Record a `my`/`state` declaration name for the innermost active
    /// scope-isolation tracker (see `block_decl_tracker`). No-op when no
    /// scope-isolating do-block is being compiled.
    ///
    /// Only a declaration in the tracked block's OWN scope counts: one in a
    /// nested block (`do { { my $x }; $x = 5 }`) is that block's to revert,
    /// and reverting it again here would undo the later write to the outer
    /// same-named variable.
    pub fn record_block_decl(&mut self, name: &str) {
        if let Some((depth, decls)) = self.block_decl_tracker.last_mut()
            && *depth == self.decl_scope_depth
        {
            decls.push(name.to_string());
        }
    }

    fn alloc_local(&mut self, name: &str) -> u32 {
        // Any binding of `name` after the signature's (a body `my`, an inline
        // loop or pointy-block parameter sharing the slot) may be writable,
        // so a call argument `$name` is no longer known to be the readonly
        // parameter (#13782).
        self.readonly_scalar_params.remove(name);
        self.writable_scalar_params.remove(name);
        self.note_lexical_infix(name);
        if let Some(&slot) = self.local_map.get(name) {
            return slot;
        }
        // A multi-param `for` loop took this name back out of `local_map` when
        // it ended (see `retired_loop_param_slots`); a later binding of the
        // same name takes the same slot rather than minting a second
        // same-named one that the VM's by-name slot resolvers cannot tell apart.
        if let Some(slot) = self.retired_loop_param_slots.remove(name) {
            self.local_map.insert(name.to_string(), slot);
            return slot;
        }
        self.alloc_fresh_local(name)
    }

    /// Allocate a BRAND-NEW local slot for `name`, unconditionally (unlike
    /// [`Self::alloc_local`], which reuses an existing same-named slot). `local_map` is
    /// repointed at the new slot. The §1.4 shadow-allocation primitive: a nested
    /// `my $x` shadowing an active-ancestor `$x` gets its own slot.
    fn alloc_fresh_local(&mut self, name: &str) -> u32 {
        let slot = self.code.locals.len() as u32;
        self.code.locals.push(name.to_string());
        let mut flags = crate::binding_desc::BindingFlags::new(
            Self::is_plain_lexical_name(name),
            Self::is_simple_scalar_store_name(name),
        );
        if Self::is_simple_array_store_name(name) {
            flags.note_simple_array_local();
        }
        if Self::is_simple_hash_store_name(name) {
            flags.note_simple_hash_local();
        }
        self.code
            .binding_descs
            .push(crate::binding_desc::BindingDesc::new(flags));
        self.local_map.insert(name.to_string(), slot);
        slot
    }

    /// See [`CompiledCode::is_plain_local`]. Scalars are stored sigil-less
    /// (`my $x` -> `"x"`), so a plain lexical is a name with no sigil, twigil,
    /// qualifier or attribute marker of any kind.
    pub fn is_plain_lexical_name(name: &str) -> bool {
        !name.is_empty()
            && !name.starts_with(['$', '@', '%', '&', '.', '!', '^', '*'])
            && name != "_"
            && !name.contains("::")
            // The subscript temporaries of a compound assignment
            // (`__mutsu_idx_N`) are read only through their own slot, so they
            // take the slot-only stores like any `my $x` (#15917 follow-up).
            && (!name.starts_with("__mutsu_") || name.starts_with("__mutsu_idx_"))
            && !name.starts_with("__ANON")
    }

    /// See [`CompiledCode::simple_scalar_local_desc`]. A plain lexical name, minus
    /// the two shapes that still reach a name-derived branch of the store
    /// cascade: a `term:<...>` definition (mirrored into its own and its
    /// package-qualified env keys on every store) and a compiler-synthesised
    /// anonymous container slot (`__ANON_HASH__`, which `is_plain_lexical_name`
    /// only rejects as a *prefix*).
    /// A plain `@` lexical: `@` followed by a name
    /// [`Self::is_simple_scalar_store_name`] admits. See
    /// `BindingFlags::simple_array_local`.
    /// A plain `@` lexical the array declaration lane may store into. A
    /// desugaring temp (`@__destructure_tmp__`, any `__`-led name) is not a
    /// user `Array`: its store keeps the source list's own itemization.
    pub fn is_simple_array_store_name(name: &str) -> bool {
        name.strip_prefix('@')
            .is_some_and(|bare| !bare.starts_with("__") && Self::is_simple_scalar_store_name(bare))
    }

    /// [`Self::is_simple_array_store_name`] for a `%` lexical.
    pub fn is_simple_hash_store_name(name: &str) -> bool {
        name.strip_prefix('%')
            .is_some_and(|bare| !bare.starts_with("__") && Self::is_simple_scalar_store_name(bare))
    }

    pub fn is_simple_scalar_store_name(name: &str) -> bool {
        Self::is_plain_lexical_name(name)
            && !crate::str_scan::has_anon_marker(name)
            && crate::compile_shared::term_symbol_from_name(name).is_none()
    }

    /// Store a finalized closure body in this frame's `closure_compiled_codes`,
    /// first baking the CREATING frame's compile-time slot for each of the
    /// closure's free variables / upvalues (`local_map` at this emit point) into
    /// `free_var_parent_slots` / `upvalue_parent_slots`. Under
    /// `MUTSU_SHADOW_SLOTS` a name can occupy several creator slots, so the
    /// runtime capture paths must use the emit-point slot instead of an
    /// `rposition` name search; with the gate off the baked data is inert
    /// (§1.3 closure-capture slot bake). Scalar free vars are stored sigil-less
    /// ("x") and `@`/`%`/`&` keep their sigil — the same convention `local_map`
    /// uses, so a direct lookup lines up.
    /// Resolve each free variable of `keys`' compiled bodies against this
    /// frame's `local_map` as it stands at the sub declaration's own emit
    /// point. See `CompiledSubDeclPlan::free_var_decl_slots` for why a runtime
    /// name search over `code.locals` cannot answer this.
    ///
    /// Both the read set (`free_var_syms`) and the write-only set
    /// (`free_var_writes`) are covered — a setter's target never appears in the
    /// former, exactly as ADR-0024's capture loop already unions them.
    /// Every local in scope with its slot, in name order: `local_map` is a
    /// hash map, and this list is stored in compiled declaration plans, so it
    /// must not inherit the map's per-process iteration order (ADR-11756
    /// §2.5).
    // Cost: O(n log n), n = locals in scope.
    pub(super) fn local_slots_by_name(&self) -> Vec<(crate::symbol::Symbol, u32)> {
        let mut out: Vec<(&String, u32)> = self.local_map.iter().map(|(n, s)| (n, *s)).collect();
        out.sort();
        out.into_iter()
            .map(|(name, slot)| (crate::symbol::Symbol::intern(name), slot))
            .collect()
    }

    pub(super) fn bake_sub_decl_free_var_slots(
        &mut self,
        keys: &[crate::symbol::Symbol],
    ) -> Vec<(crate::symbol::Symbol, u32)> {
        let mut out: Vec<(crate::symbol::Symbol, u32)> = Vec::new();
        for key in keys {
            let Some(cf) = self.compiled_functions.get(key) else {
                continue;
            };
            let syms = cf
                .code
                .free_var_syms
                .iter()
                .chain(cf.code.free_var_writes.iter())
                .copied();
            for sym in syms {
                if out.iter().any(|(s, _)| *s == sym) {
                    continue;
                }
                if let Some(slot) = sym.with_str(|s| self.local_map.get(s).copied()) {
                    out.push((sym, slot));
                }
            }
        }
        // A closure this frame makes before the sub is registered captures a
        // variable the sub rebinds with `:=`: the frame gives that capture a
        // binding cell, as for a rebind in a sibling closure (#24390).
        for key in keys {
            let rebound: Vec<_> = self
                .compiled_functions
                .get(key)
                .into_iter()
                .flat_map(|cf| &cf.code.free_var_rebinds)
                .map(|&sym| (sym, sym.with_str(|s| self.local_map.get(s).copied())))
                .collect();
            for (sym, slot) in rebound {
                if slot.is_some() {
                    self.code.note_rebound_slot(slot);
                } else if !self.code.rebound_free_names.contains(&sym) {
                    // A variable of a scope further out (#25692).
                    self.code.rebound_free_names.push(sym);
                }
            }
        }
        // A body that names lexicals by string (`EVAL`, `::('$x')`) may read any
        // lexical visible here, not only its free variables: bake them all, so
        // the registration captures each one's declaration cell and the lookup
        // answers it rather than a caller's same-named binding (#13604).
        //
        // At the unit's top level `local_map` already answers what each name
        // means for the whole scope. In a nested block it answers what the
        // name means *so far* -- an outer `$x` the block redeclares further
        // down, which the string lookup must not reach (roast
        // `S04-declarations/my-6e.t`), is left out. A sub of a routine has its
        // aliases instead (`alloc_lexsub_free_aliases`).
        let at_unit_top = !self.in_lexical_scope
            && self.local_scopes.len().checked_sub(1) == Some(self.unit_root_scope);
        let in_mainline_block = !at_unit_top
            && !self.binds_lexsub_free_vars()
            && crate::qualified::is_global_package(crate::symbol::Symbol::intern(
                &self.current_package,
            ));
        let names_lexicals = (at_unit_top || in_mainline_block)
            && keys.iter().any(|key| {
                self.compiled_functions
                    .get(key)
                    .is_some_and(|cf| cf.code.static_name_lookup)
            });
        if names_lexicals {
            // A name the body declares itself (a `my`, a parameter) is its own
            // binding, which the lookup must reach first: the capture is
            // consulted ahead of the frame (`unit_lexical_slot`).
            let declared_in_body = |name: &str| {
                keys.iter().any(|key| {
                    self.compiled_functions
                        .get(key)
                        .is_some_and(|cf| cf.code.locals.iter().any(|l| l == name))
                })
            };
            // One that only blocks of the body declare is the outer one in the
            // rest of it.
            let only_in_blocks = |name: &str| {
                let sym = crate::symbol::Symbol::intern(name);
                keys.iter().all(|key| {
                    self.compiled_functions
                        .get(key)
                        .is_none_or(|cf| cf.code.local_hides_outer(sym))
                })
            };
            let declared_later = |name: &str| {
                let nearest = self.local_scopes.iter().rev().find(|f| f.declares(name));
                in_mainline_block && nearest.is_some_and(|frame| !frame.contains_key(name))
            };
            let mut visible: Vec<(&String, &u32)> = self
                .local_map
                .iter()
                .filter(|(name, _)| {
                    crate::env::is_user_variable_key(name)
                        && !name.starts_with("__")
                        && (!declared_in_body(name) || only_in_blocks(name))
                        && !declared_later(name)
                })
                .collect();
            // `local_map` is a hash map; keep the bake deterministic.
            visible.sort();
            for (name, slot) in visible {
                let sym = crate::symbol::Symbol::intern(name);
                if !out.iter().any(|(s, _)| *s == sym) {
                    out.push((sym, *slot));
                }
            }
            if at_unit_top {
                self.unit_reflective_sub_keys.extend_from_slice(keys);
            }
        } else if at_unit_top {
            self.unit_top_sub_keys.extend_from_slice(keys);
        }
        out
    }

    /// Record on each routine [`Self::unit_reflective_sub_keys`] names the
    /// lexicals declared only in this unit's nested blocks: the program scope
    /// binds them while such a block runs, and a routine declared at the top
    /// level must not see them by string (#13604). A name the top level also
    /// declares is the routine's own outer lexical and stays visible. The set
    /// is recorded even when empty: it also marks the routine as one whose
    /// lexical outer is the unit's top level, which hides a block-scoped
    /// `use`'s imports at call time.
    // Cost: O(b + r * c), b = block-declared names, r = such routines, c = the
    // cost of copying one routine's compiled function.
    fn record_unit_hidden_lexicals(&mut self) {
        if self.unit_reflective_sub_keys.is_empty() && self.unit_top_sub_keys.is_empty() {
            return;
        }
        let top = self.local_scopes.get(self.unit_root_scope);
        let block_types = &self.unit_block_lexical_types;
        // The type-only key (`term_names::lexical_type_key`) of such a type
        // is hidden with it: a hidden bare name otherwise answers from it.
        let block_type_keys: std::collections::HashSet<String> = block_types
            .iter()
            .filter(|name| {
                !top.is_some_and(|frame| {
                    frame
                        .declared_type(name)
                        .is_some_and(|registered| registered.contains('\u{0}'))
                })
            })
            .map(|name| crate::term_names::lexical_type_key(name))
            .collect();
        let mut names: Vec<&String> = self
            .unit_block_lexicals
            .iter()
            .filter(|name| {
                // Such a key hides one the top level declares, which the
                // routine finds in the package's or the unit's table.
                if name.starts_with(crate::meta_ns::ENUM_BARE_PREFIX) {
                    return true;
                }
                (crate::env::is_user_variable_key(name) || block_type_keys.contains(name.as_str()))
                    && !name.starts_with("__")
                    && !top.is_some_and(|frame| {
                        frame.contains_key(*name)
                            // ADR-20766: a block's lexical type that shadows
                            // a package type the top level declares is still
                            // hidden; the routine then finds the package's.
                            && !(block_types.contains(name.as_str())
                                && frame
                                    .declared_type(name)
                                    .is_some_and(|registered| !registered.contains('\u{0}')))
                    })
            })
            .collect();
        names.sort();
        let hidden: std::sync::Arc<rustc_hash::FxHashSet<crate::symbol::Symbol>> =
            std::sync::Arc::new(
                names
                    .into_iter()
                    .map(|name| crate::symbol::Symbol::intern(name))
                    .collect(),
            );
        for key in std::mem::take(&mut self.unit_reflective_sub_keys) {
            let Some(cf) = self.compiled_functions.get(&key) else {
                continue;
            };
            let mut cf = CompiledFunction::clone(cf);
            std::sync::Arc::make_mut(&mut cf.code).unit_hidden_lexicals =
                Some(std::sync::Arc::clone(&hidden));
            self.compiled_functions.insert(key, cf);
        }
        // Any other top-level routine reads by name only what its code names
        // (a `&infix:<cmp>` a body or a parameter default resolves, a free
        // variable): its frame hides those of the block-only lexicals, so a
        // mainline block that calls it does not lend it its own `my`
        // (#17630). A routine that names none of them gets no set, and its
        // frame pays nothing per call.
        for key in std::mem::take(&mut self.unit_top_sub_keys) {
            let Some(cf) = self.compiled_functions.get(&key) else {
                continue;
            };
            let mut named: rustc_hash::FxHashSet<crate::symbol::Symbol> = hidden
                .iter()
                .copied()
                .filter(|sym| routine_may_name(cf, *sym))
                .collect();
            // A hidden block type's type-only key goes with its spelling.
            let type_keys: Vec<crate::symbol::Symbol> = named
                .iter()
                .map(|sym| crate::term_names::lexical_type_key_sym(*sym))
                .filter(|key| hidden.contains(key))
                .collect();
            named.extend(type_keys);
            if named.is_empty() {
                continue;
            }
            let mut cf = CompiledFunction::clone(cf);
            std::sync::Arc::make_mut(&mut cf.code).unit_hidden_lexicals =
                Some(std::sync::Arc::new(named));
            self.compiled_functions.insert(key, cf);
        }
    }

    /// The slots of `baked` (a [`Self::bake_sub_decl_free_var_slots`] result)
    /// whose name a plain `my` STATEMENT declares in the innermost scope — the
    /// scope the sub itself is declared in, whose top its hoisted registration
    /// runs at. A parameter of that scope (`for 1..4 -> $a, $b`) is bound
    /// before the hoist by no declaration store, so it is not one of them.
    /// With `bound`, also a name a `my` binds: such a declaration adopts no
    /// seeded cell, but a sub below it captures what it bound.
    /// See `CompiledSubDeclPlan::hoist_seed_slots`.
    // Cost: O(b), b = `baked`.
    pub(super) fn own_scope_decl_slots(
        &self,
        baked: &[(crate::symbol::Symbol, u32)],
        bound: bool,
    ) -> Vec<u32> {
        let Some(own) = self.local_scopes.last() else {
            return Vec::new();
        };
        baked
            .iter()
            .filter(|(sym, _)| {
                sym.with_str(|s| {
                    own.contains_key(s)
                        && (self.my_vars_current_scope.contains(s)
                            || self.declares_constant_variable_here(s)
                            || (bound && self.bound_vars_current_scope.contains(s)))
                })
            })
            .map(|(_, slot)| *slot)
            .collect()
    }

    /// Whether the innermost scope declares the variable `name` (a scalar
    /// without its sigil) as a `constant $name`, `@name` or `%name`.
    // Cost: O(|name|).
    fn declares_constant_variable_here(&self, name: &str) -> bool {
        if name.starts_with(['@', '%']) {
            // Keyed by the sigil and the name, which has its sigil itself.
            self.constant_vars_current_scope
                .contains(&format!("{}{name}", &name[..1]))
        } else {
            self.constant_vars_current_scope
                .contains(&const_fold::scalar_constant_key(name))
        }
    }

    pub(super) fn add_closure_code_baked(&mut self, mut compiled: CompiledCode, esc: bool) -> u32 {
        self.note_eval_mainline_closure(&mut compiled);
        // What an `EVAL` in the closure can mean is found through this code.
        if compiled.static_name_lookup && !compiled.body_block_free.is_empty() {
            let mut of_block = self.block_names_for_eval();
            of_block.retain(|name| compiled.body_block_free.contains(&Symbol::intern(name)));
            self.evalled_block_names.extend(of_block);
        }
        compiled.enclosing_import_chain = self.lexical_import_chain.iter().rev().copied().collect();
        compiled.enclosing_import_regions =
            self.import_region_chain.iter().rev().copied().collect();
        compiled.own_rewritten_routines = self.own_rewritten_routines();
        self.note_lexsub_origins(&mut compiled);
        if !self.lexical_import_chain.is_empty() {
            compiled.enclosing_routine_decls = self
                .inherited_scope_routine_decls
                .iter()
                .chain(self.scope_routine_decls.iter())
                .map(|&(_, decl)| decl)
                .collect();
            compiled.enclosing_set_decl_marks = self
                .lexical_import_chain
                .iter()
                .filter_map(|id| {
                    let mark = *self.lexical_set_decl_mark.get(id)?;
                    Some((*id, u32::try_from(mark).ok()?))
                })
                .collect();
        }
        compiled.free_var_parent_slots = compiled
            .free_var_syms
            .iter()
            .map(|sym| sym.with_str(|s| self.local_map.get(s).copied()))
            .collect();
        compiled.upvalue_parent_slots = compiled
            .upvalue_syms
            .iter()
            .map(|sym| sym.with_str(|s| self.local_map.get(s).copied()))
            .collect();
        // ADR-0032 D2: bubble this closure's container-capture edges (D1-
        // recorded during its own compile) to whichever ancestor frame owns
        // each name, as a decl-site boxing request. This is the same
        // attachment-time bubbling `compile_named_sub_body` and
        // `compile_method_body` perform for their own nested-code kind.
        if !compiled.container_ref_capture_syms.is_empty() {
            self.bubble_container_ref_capture_syms(&compiled.container_ref_capture_syms);
        }
        self.code.add_closure_code(compiled, esc)
    }

    /// ADR-0032 D2: propagate a nested compiled code's container-capture
    /// edges (`container_ref_capture_syms`, populated by D1 in
    /// [`Self::emit_wrap_var_ref`]) to the frame that actually owns each
    /// name. If `self` (the frame the nested code was just attached to)
    /// declares the name as a local, record its slot as a decl-site boxing
    /// request in `needs_cell_ref_capture_slots` — `exec_set_local_op` boxes
    /// that slot into a shared `ContainerRef` cell at its declaration
    /// (`box_decl_local_cell`). Otherwise the name is free in `self` too, so
    /// republish it into `self`'s own `container_ref_capture_syms`: the
    /// request keeps bubbling to whichever ancestor frame is two or more
    /// levels up (probe `L`/`Z4` in ADR-0032 §1.4) — the same transitive
    /// shape `named_sub_captures` / `needs_cell_named_sub_free` bubbling
    /// already uses. Slot-addressed on the Half-A side (never name-addressed)
    /// so a same-named sibling-block `my` is never mistakenly boxed
    /// (`t/list-alias-shadowed-name.t`).
    pub(super) fn bubble_container_ref_capture_syms(&mut self, child_syms: &[Symbol]) {
        for sym in child_syms {
            let owner_slot = sym.with_str(|s| self.local_map.get(s).copied());
            if let Some(parent_slot) = owner_slot {
                if !self
                    .code
                    .needs_cell_ref_capture_slots
                    .contains(&parent_slot)
                {
                    self.code.needs_cell_ref_capture_slots.push(parent_slot);
                }
            } else {
                if !self.code.container_ref_capture_syms.contains(sym) {
                    self.code.container_ref_capture_syms.push(*sym);
                }
                self.code.deferred_root_syms.retain(|s| s != sym);
            }
        }
    }

    /// The full lexical scope chain visible right here, outermost first: the
    /// enclosing compilation's scopes followed by this one's. The frames are
    /// shared, not copied: a nested compiler holds them while it runs, and a
    /// frame this compiler writes afterwards is copied then
    /// (`Rc::make_mut`) only if one still does.
    // Cost: O(s), s = scope frames (one reference count each).
    fn full_scope_chain(&self) -> Vec<std::rc::Rc<lex_scope::ScopeFrame>> {
        self.enclosing_scopes
            .iter()
            .chain(self.local_scopes.iter())
            .cloned()
            .collect()
    }

    /// Whether a `my &name` (or `&name := …`) binding is declared in a lexical
    /// scope that is still ACTIVE at this point of the compilation.
    ///
    /// Raku's rule is that such a binding shadows any package/registry routine
    /// of the same name, so a bare-name call must reach the binding. Asking
    /// `local_map` instead would be wrong: it is monotonic, so it keeps names
    /// left behind by already-popped SIBLING blocks and would capture a call
    /// that is no longer in the binding's scope.
    pub fn amp_binding_in_active_scope(&self, name: &str) -> bool {
        self.amp_binding_state(name) == AmpBinding::Visible
    }

    /// Whether a bare `name` call here reaches a `my &name` binding, a routine
    /// a nearer scope declares that shadows such a binding (#13855), or
    /// neither.
    ///
    /// Cost: O(s + r), s = scope frames, r = active routine declarations.
    pub fn amp_binding_state(&self, name: &str) -> AmpBinding {
        let sym = Symbol::intern(name);
        if crate::qualified::is_qualified(sym) {
            return AmpBinding::None;
        }
        let key = crate::symbol::amp_sym(sym).as_str();
        // The innermost local scope frame binding `&name` (its depth, frame
        // index + 1); an enclosing compiler's frame is below every local one.
        let local_level = self
            .local_scopes
            .iter()
            .rposition(|frame| frame.contains_key(key))
            .map(|i| i + 1);
        let bound = local_level.is_some()
            || self
                .enclosing_scopes
                .iter()
                .any(|frame| frame.contains_key(key));
        if !bound {
            // A routine the chunk's own code declares is nearer.
            if self.param_chunk_visible_amps.contains(key)
                && !self.scope_routine_decls.iter().any(|&(_, d)| d == sym)
            {
                return AmpBinding::Visible;
            }
            if let Some(state) = self.eval_caller_binding(sym) {
                return state;
            }
            // An `EVAL`'s caller's `&name` (`seed_eval_caller_code_vars`) is
            // not a scope frame here, but the unit's own `sub name` shadows it
            // all the same (#13855).
            let declared_here = || self.scope_routine_decls.iter().any(|&(_, d)| d == sym);
            if self.enclosing_local_names.contains(key) && declared_here() {
                return AmpBinding::ShadowedByRoutine;
            }
            // A `my &name` another statement of the class body declares.
            if self.class_body_static_code_vars.contains(key) && !declared_here() {
                return AmpBinding::Visible;
            }
            return AmpBinding::None;
        }
        // A routine a nearer scope declares (`my &h = ...; { sub h {...}; h() }`)
        // is what the name means there, not the outer binding (#13855). A
        // binding only an enclosing compilation holds (an `EVAL`'s caller) is
        // further out than every declaration of this one.
        let shadowed = self.scope_routine_decls.iter().any(|&(level, decl)| {
            decl == sym && local_level.is_none_or(|bound_at| level > bound_at)
        });
        // So is one that a block around this body declares, inside the scope
        // of the binding: the body holds it (`inherit_block_lexsubs`).
        let shadowed = shadowed
            || local_level.is_none()
                && (self.enclosing_lexsubs.contains(&sym) || self.routine_of_scope_hides(sym, key));
        if shadowed {
            AmpBinding::ShadowedByRoutine
        } else if self.import_hides_amp(name) {
            AmpBinding::None
        } else {
            AmpBinding::Visible
        }
    }

    /// Whether a scope around this body declares the routine `name` nearer than
    /// any of them binds its `key` (`&name`): a package's `sub f` inside a
    /// `my &f` of the file.
    // Cost: O(s), s = the scopes around the body.
    fn routine_of_scope_hides(&self, name: Symbol, key: &str) -> bool {
        let scopes = &self.enclosing_scopes;
        let Some(bound) = scopes.iter().rposition(|frame| frame.contains_key(key)) else {
            return false;
        };
        scopes[bound + 1..]
            .iter()
            .any(|frame| frame.declares_routine(name))
            // A variable of a block in the body is nearer than the body's subs.
            || !self.body_block_names.contains(key)
                && self
                .type_body_subs
                .iter()
                .any(|(scopes_around, subs)| bound < *scopes_around && subs.contains(&name))
    }

    /// Hand a nested body's compiler the chain it is being compiled inside, so a
    /// symbolic deref in that body still sees the enclosing scopes.
    /// Seed the enclosing-sigilless set from an interpret-path caller (the multi
    /// / user-sub fallback), which compiles a routine body with a fresh compiler
    /// that has no signature context. Without this, a nested closure in the body
    /// would compile a bare reference to a `\thing` parameter as a bareword and
    /// lose the capture. Public so `Interpreter::compile_block_value_opts` can
    /// call it. No-op for the common empty case.
    pub fn seed_enclosing_sigilless(&mut self, names: &[String]) {
        self.enclosing_sigilless.extend(names.iter().cloned());
    }

    /// Seed which of the enclosing terms name a type, whose subscript
    /// parameterizes it (`LV[Str]` of an imported `role LV[::T]`).
    // Cost: O(n), n = `names`.
    pub fn seed_enclosing_type_terms(&mut self, names: &[String]) {
        self.enclosing_imported_terms.extend(names.iter().cloned());
    }

    /// Seed the `&name` parameters (`for @l -> &middleware`, `.map(-> &f {..})`)
    /// a re-compile of a block body finds already bound in env: the fresh
    /// compiler has no slot for them, but they are lexical bindings of the
    /// body all the same (`bound_amp_reads`).
    // Cost: O(p), p = parameters.
    pub fn seed_prebound_amp_params(&mut self, params: &[String]) {
        self.prebound_amp_params
            .extend(params.iter().filter(|p| p.starts_with('&')).cloned());
    }

    /// Seed the placeholder parameters an interpret-path caller has already
    /// BOUND (in env) before re-compiling a block body with a fresh compiler
    /// (`call_sub_value` → `eval_block_value`). The body of
    /// `{ 0 <= $^p <= 5 }` reaches that fresh compiler as bare statements —
    /// the chained-comparison desugar wraps them in a compiler-generated
    /// DoBlock, whose stray-placeholder check would otherwise die on `$^p`
    /// even though the closure's own signature bound it. Stored caret-form
    /// (`^p`), sigil stripped, matching `collect_unattached_placeholders`.
    /// Give the chunk a local slot for the topic `$_`, so the body reads it
    /// with `GetLocal` instead of by name. Only for an inline map/grep body
    /// that cannot observe its topic's container (#19323): the loop then
    /// seeds the slot with each element instead of binding `_` in the env.
    // Cost: O(1).
    pub fn seed_topic_local(&mut self) {
        // The slot has its own hidden name, so no by-name slot resolver or
        // env/slot coherence check pairs it with the env's `_`; `$_` reads
        // resolve to it through `local_map`.
        let slot = self.alloc_fresh_local(crate::symbol::wk::loop_topic().as_str());
        self.local_map.insert("_".to_string(), slot);
    }

    /// Tell the chunk that whoever reads the Pair it ends with copies the
    /// Pair's value: no Pair takes its value's container. Only for a body
    /// whose one Pair is that one
    /// ([`for_topic_alias::copied_pair_topic_unobservable`]).
    // Cost: O(1).
    pub fn seed_copied_pairs(&mut self) {
        self.copied_pairs = true;
    }

    /// Tell the chunk it is the body of an inline map/grep callback with these
    /// parameters. `topic_is_element`: `$_` is the element itself (the implicit
    /// topic, a `WhateverCode`'s `*`), not a readonly parameter.
    // Cost: O(p), p = parameters.
    pub fn seed_inline_callback_params(&mut self, params: &[String], topic_is_element: bool) {
        self.inline_callback_params = params.iter().cloned().collect();
        self.inline_callback_topic = topic_is_element;
        if topic_is_element {
            self.inline_callback_params.remove("_");
        }
    }

    /// Record which parameters of an inline map/grep callback are read-only,
    /// as compiling the callback on its own does. `alias_param`: the callback
    /// is a pointy block with one parameter and no traits (`-> $x { }`), which
    /// has no `ParamDef`. Answers the names among them that `body` may write,
    /// for the caller to mark: the loop binds the parameters itself.
    // Cost: O(p * n), p = parameters, n = AST nodes of the body.
    pub fn seed_readonly_callback_params(
        &mut self,
        params: &[String],
        param_defs: &[crate::ast::ParamDef],
        alias_param: bool,
        body: &[Stmt],
    ) -> Vec<String> {
        self.note_decont_scalar_params(param_defs);
        if alias_param
            && let [param] = params
            && param != "_"
            && !param.starts_with(['@', '%', '&', '*', '\\'])
        {
            self.readonly_scalar_params.insert(param.clone());
        }
        params
            .iter()
            .filter(|param| {
                self.readonly_scalar_params.contains(*param)
                    && crate::ast::scalar_writes::writes_scalar(body, param)
            })
            .cloned()
            .collect()
    }

    /// Give the chunk a hidden local slot for each of an inline map/grep
    /// callback's plain scalar parameters (sigil-less names), in order, so the
    /// body reads them with `GetLocal` instead of by name (#22907). The loop
    /// seeds the slots with each group's elements and binds nothing in the
    /// env, so only a body that cannot reach a parameter by name may take
    /// them ([`Compiler::loop_params_slot_closed`]).
    // Cost: O(p), p = parameters.
    pub fn seed_param_locals(&mut self, names: &[String]) {
        for name in names {
            let slot = self.alloc_fresh_local(crate::symbol::wk::loop_param().as_str());
            self.local_map.insert(name.clone(), slot);
        }
    }

    /// Whether an inline loop body reads its parameters `names` only through
    /// the compiler's slots (see `loop_param_slots.rs`).
    // Cost: O(n * p), n = AST nodes of the body, p = parameters.
    pub fn loop_params_slot_closed(body: &[Stmt], names: &[String]) -> bool {
        loop_param_slots::loop_params_slot_closed(body, names)
    }

    pub fn seed_prebound_placeholders(&mut self, params: &[String]) {
        for p in params {
            let bare = p.trim_start_matches(['$', '@', '%', '&']);
            if bare.starts_with('^') {
                self.prebound_placeholder_params.insert(bare.to_string());
            }
        }
    }

    /// Give the body of a named routine or method, which is late-bound, the
    /// import sets of the unit's `use`s the compile has not reached yet.
    fn inherit_deferred_unit_sets(&self, sub: &mut Compiler) {
        for id in &self.deferred_unit_sets {
            if !sub.lexical_import_chain.contains(id) {
                sub.lexical_import_chain.insert(0, *id);
            }
        }
    }

    /// Whether the bare word `name` is a type capture (`::T`) of a frame
    /// AROUND the code being compiled, and not shadowed by one of this frame's
    /// own.
    // Cost: O(1), two hash probes.
    fn in_closure_body_for_type_capture(&self, name: &str) -> bool {
        self.enclosing_type_captures.contains(name) && !self.type_capture_locals.contains(name)
    }

    /// Whether the bare word `name` is this routine's own type capture: a
    /// `::T` of its signature, or a type parameter of the role whose method
    /// (or a block in one) is being compiled. A lexical type or a local of
    /// the same spelling declared in this frame is the nearer binding.
    // Cost: O(r), r = the role's type parameters.
    fn reads_own_type_capture(&self, name: &str) -> bool {
        if name.contains("::")
            || self.lexical_types_in_scope.contains(name)
            || self.local_map.contains_key(name)
        {
            return false;
        }
        self.type_capture_locals.contains(name)
            || self.role_type_param_names.iter().any(|p| {
                p.strip_prefix(crate::ast::TYPE_CAPTURE_PREFIX)
                    .is_some_and(|captured| captured == name)
            })
    }

    /// Whether the return spec `spec` of the routine this compiler compiles
    /// can name nothing an activation binds (ADR-21102 §2.1): each of its
    /// names (the base and each type argument, smileys stripped) is declared
    /// in no scope around the declaration, or only as a lexical type. A type
    /// capture, a sigilless or other local, a constant, a spelling this does
    /// not parse, or code inside an `EVAL` makes it `false`. Call it once the
    /// routine's parameters are declared.
    // Cost: O(n·s), n = names in the spec, s = scopes in the enclosing chain.
    pub(super) fn return_spec_capture_free(&self, spec: &str) -> bool {
        if self.in_eval_lineage {
            return false;
        }
        let strip = |name: &str| -> Option<String> {
            let base = crate::type_smiley::strip_type_smiley(name.trim());
            let plain = !base.is_empty()
                && base.split("::").all(|seg| {
                    !seg.is_empty()
                        && seg.starts_with(|c: char| c.is_alphabetic() || c == '_')
                        && seg
                            .chars()
                            .all(|c| c.is_alphanumeric() || c == '_' || c == '-')
                });
            plain.then(|| base.to_string())
        };
        let mut names = Vec::new();
        match spec.split_once('[') {
            None => names.push(strip(spec)),
            Some((base, rest)) => {
                let Some(args) = rest.strip_suffix(']') else {
                    return false;
                };
                if args.contains(['[', ']', '(', ')']) {
                    return false;
                }
                names.push(strip(base));
                names.extend(args.split(',').map(strip));
            }
        }
        names.into_iter().all(|name| {
            let Some(name) = name else {
                return false;
            };
            let head = name.split("::").next().unwrap_or(&name).to_string();
            [name.as_str(), head.as_str()]
                .into_iter()
                .all(|n| self.names_no_activation_binding(n))
        })
    }

    /// Whether every typed parameter of the routine or closure this compiler
    /// compiles names nothing an activation binds (ADR-22584 §2.1). A type-only
    /// parameter (`sub f(Store)`) may name an enum value, and a signature that
    /// binds a name per activation (`::T`, `\x`) refuses outright. Call it once
    /// the parameters are declared.
    // Cost: O(p·s), p = parameters, s = scopes in the enclosing chain.
    pub(super) fn param_types_capture_free(&self, param_defs: &[crate::ast::ParamDef]) -> bool {
        !crate::ast::ParamDef::any_binds_per_activation_name(param_defs)
            && param_defs.iter().all(|pd| {
                pd.type_constraint.as_deref().is_none_or(|tc| {
                    // `Real()` reads what its target's name does.
                    let tc = crate::opcode::inline_param_admission::identity_coercion_base(tc)
                        .unwrap_or(tc);
                    !pd.is_type_only() && self.return_spec_capture_free(tc)
                })
            })
    }

    /// Whether resolving return spec `spec` reads nothing but the declaring
    /// package and the registry: it is capture-free
    /// ([`Self::return_spec_capture_free`]) and names no lexical type, whose
    /// storage name only the declaring scope's env maps (ADR-0047). A TRIR
    /// routine checks such a spec after its body without the callee's env
    /// (ADR-21102 §2.5).
    // Cost: O(n·s), n = names in the spec, s = scopes in the enclosing chain.
    pub(super) fn return_spec_env_free(&self, spec: &str) -> bool {
        self.return_spec_capture_free(spec)
            && spec
                .split(['[', ']', ','])
                .map(|name| crate::type_smiley::strip_type_smiley(name.trim()))
                .filter(|name| !name.is_empty())
                .all(|name| {
                    let head = name.split("::").next().unwrap_or(name);
                    !self.lexical_types_in_scope.contains(name)
                        && !self.lexical_types_in_scope.contains(head)
                })
    }

    /// Whether the bare `name` is a type capture of this code or of a scope
    /// around it, a role's type parameters included.
    // Cost: O(p), p = the role's type parameters.
    fn names_type_capture(&self, name: &str) -> bool {
        self.type_capture_locals.contains(name)
            || self.enclosing_type_captures.contains(name)
            || self.role_type_param_names.iter().any(|p| {
                p == name
                    || p.strip_prefix(crate::ast::TYPE_CAPTURE_PREFIX)
                        .is_some_and(|captured| captured == name)
            })
    }

    /// Whether the bare `name` is bound by no scope around this code to
    /// anything but a lexical type (a helper of
    /// [`Self::return_spec_capture_free`]).
    // Cost: O(s), s = scopes in the enclosing chain.
    fn names_no_activation_binding(&self, name: &str) -> bool {
        let captured = self.names_type_capture(name);
        // A name a `use` bound is the module's export, the same in every
        // activation, unless a sigilless binding of this frame shadows it.
        let imported = self.names_imported_term(name);
        let bound = (!imported
            && (self.sigilless_locals.contains(name) || self.enclosing_sigilless.contains(name)))
            || self.constant_vars_in_scope.contains(name)
            || self.enclosing_term_constants.contains(name)
            || self.eval_outer_term_names.contains(name)
            || ((self.local_map.contains_key(name) || self.enclosing_local_names.contains(name))
                && !self.lexical_types_in_scope.contains(name));
        !captured && !bound
    }

    /// Whether `name` is a term a `use` bound here or in an enclosing frame,
    /// and no sigilless binding of this frame shadows it.
    // Cost: O(1) expected.
    fn names_imported_term(&self, name: &str) -> bool {
        if self.sigilless_locals.contains(name) {
            self.imported_terms.contains(name)
        } else {
            self.enclosing_imported_terms.contains(name)
        }
    }

    /// Hand `sub` the terms a `use` bound that are visible here.
    // Cost: O(t), t = imported terms in scope.
    fn inherit_imported_terms(&self, sub: &mut Compiler) {
        sub.body_imported_terms
            .extend(self.body_imported_terms.iter().cloned());
        sub.enclosing_imported_terms.extend(
            self.imported_terms
                .iter()
                .chain(self.enclosing_imported_terms.iter())
                .filter(|name| {
                    self.imported_terms.contains(*name) || !self.sigilless_locals.contains(*name)
                })
                .cloned(),
        );
    }

    fn inherit_enclosing_scopes(&self, sub: &mut Compiler) {
        for op in &self.lexical_infix_ops {
            if !sub.lexical_infix_ops.contains(op) {
                sub.lexical_infix_ops.push(op.clone());
            }
        }
        sub.enclosing_scopes = self.full_scope_chain();
        sub.declaring_scopes = self.declaring_scopes.clone();
        sub.type_body_subs = self.type_body_subs.clone();
        sub.routine_answers = self.routine_answers.clone();
        self.inherit_my_over_our(sub);
        self.add_homes_declared_below(sub);
        sub.enclosing_unit_root = self.unit_root_index();
        // Code nested in a closure body is still inside it (ADR-12529).
        sub.in_closure_body |= self.in_closure_body;
        sub.topic_is_outer |= self.topic_is_outer;
        sub.in_eval_lineage |= self.in_eval_lineage;
        sub.outside_eval_names.clone_from(&self.outside_eval_names);
        sub.hoisted_from_names = self.evalled_names_of_hoisting_blocks();
        sub.type_body_constants = self.type_body_constants_of_chunk();
        self.inherit_imported_terms(sub);
        sub.outer_write_names = std::sync::Arc::clone(&self.outer_write_names);
        sub.caller_scope_names = std::sync::Arc::clone(&self.caller_scope_names);
        sub.keep_caller_scope_names();
        sub.rebound_scalars = std::sync::Arc::clone(&self.rebound_scalars);
        sub.unit_writes = std::sync::Arc::clone(&self.unit_writes);
        sub.own_map_depth = self.own_map_depth;
        // Hand down every sigilless binding visible here (this frame's own plus
        // the ones it inherited) so a nested closure recognizes a bare reference
        // to an enclosing `\thing` / `my \x` as a lexical capture, not a bareword.
        sub.enclosing_sigilless
            .extend(self.sigilless_locals.iter().cloned());
        sub.enclosing_sigilless
            .extend(self.enclosing_sigilless.iter().cloned());
        // Every sigil-less constant visible here (this frame's own and the
        // ones it inherited): a bare read of one in the nested code is a
        // captured read of its term key.
        sub.enclosing_term_constants.extend(
            self.constant_vars_in_scope
                .iter()
                .chain(self.enclosing_term_constants.iter())
                .cloned(),
        );
        sub.enclosing_type_captures.extend(
            self.type_capture_locals
                .iter()
                .chain(self.enclosing_type_captures.iter())
                .cloned(),
        );
        // The names this frame's `local_map` holds, and those the scopes
        // around the nested code declare -- also the ones they declare later:
        // a routine hoisted to its scope's entry is compiled before the
        // scope's own `my`s are (#13377), and a nested block's same-named
        // `my` in the routine shadows them only for that block.
        self.enclosing_local_names.nested(
            &mut sub.enclosing_local_names,
            self.local_map.keys(),
            sub.enclosing_scopes.clone(),
        );
        sub.detached_from_scopes = self.detached_from_scopes;
        sub.eval_caller_vars = self.eval_caller_vars.clone();
        sub.enclosing_underscore_implicit = if self.local_map.contains_key("@_") {
            self.implicit_underscore
        } else {
            self.enclosing_underscore_implicit
        };
        sub.outer_named_args = self.outer_named_args && !self.local_map.contains_key("%_");
        sub.enclosing_args_past_routine = !self.local_map.contains_key("@_")
            && (self.is_routine || self.enclosing_args_past_routine);
        sub.enclosing_named_underscore_implicit = if self.local_map.contains_key("%_") {
            self.implicit_named_underscore
        } else {
            self.enclosing_named_underscore_implicit
        };
        // A routine around the nested code shadows a same-named class/package
        // `my`; see `CompiledCode::routine_scoped_free`. A unit's mainline
        // compiled under a loader routine's frame is no such routine (#18017).
        sub.routine_scoped_names
            .extend(self.routine_scoped_names_here().cloned());
        self.inherit_body_block_names(sub);
        // What the statement of a package body sees around it, a closure in
        // the statement sees too.
        sub.package_body_lexicals
            .extend(self.package_body_lexicals.iter().cloned());
        sub.class_body_static_code_vars
            .extend(self.class_body_static_code_vars.iter().cloned());
        sub.native_attributes = std::sync::Arc::clone(&self.native_attributes);
        sub.class_body_our_code_vars
            .extend(self.class_body_our_code_vars.iter().cloned());
        // A `:=`-bound container-less scalar stays container-less inside the
        // closures and routines that capture it (`for $l` iterates there too).
        // Ours are inherited as they stand; an ancestor's only while this scope
        // does not declare the same name itself (that declaration shadows it).
        sub.enclosing_noncontainer_bound_vars
            .extend(self.noncontainer_bound_vars.iter().cloned());
        self.pass_on_bare_params(sub);
        // A name this scope rebinds is writable there, so only the ones it
        // does not declare itself carry over (conservative: unsure = writable).
        if self.readonly_env_topic && !self.local_map.contains_key("_") {
            sub.enclosing_readonly_scalar_params.insert("_".to_string());
        }
        sub.enclosing_readonly_scalar_params.extend(
            self.readonly_scalar_params
                .iter()
                .chain(
                    self.enclosing_readonly_scalar_params
                        .iter()
                        .filter(|n| !self.local_map.contains_key(n.as_str())),
                )
                .cloned(),
        );
        sub.enclosing_writable_scalar_params.extend(
            self.writable_scalar_params
                .iter()
                .chain(
                    self.enclosing_writable_scalar_params
                        .iter()
                        .filter(|n| !self.local_map.contains_key(n.as_str())),
                )
                .cloned(),
        );
        sub.enclosing_noncontainer_bound_vars.extend(
            self.enclosing_noncontainer_bound_vars
                .iter()
                .filter(|n| !self.local_map.contains_key(n.as_str()))
                .cloned(),
        );
        sub.lexical_sub_free_vars = self.lexical_sub_free_vars.clone();
        sub.lexical_sub_written_vars = self.lexical_sub_written_vars.clone();
        sub.variables_pragma = self.variables_pragma;
        sub.role_type_param_names = self.role_type_param_names.clone();
        sub.lexical_import_chain = self.lexical_import_chain.clone();
        sub.import_region_chain = self.import_region_chain.clone();
        sub.hidden_imports = std::sync::Arc::clone(&self.hidden_imports);
        sub.lexical_set_decl_mark = self.lexical_set_decl_mark.clone();
        sub.lexical_set_scope = self.lexical_set_scope.clone();
        sub.unit_set_line = self.unit_set_line.clone();
        sub.unit_active_sets = self.unit_active_sets.clone();
        // The routines declared in the scopes around this body shadow as
        // they do at the enclosing level.
        sub.inherited_scope_routine_decls = self
            .inherited_scope_routine_decls
            .iter()
            .chain(self.scope_routine_decls.iter())
            .copied()
            .collect();
        sub.outer_routine_names = self.outer_routine_names.clone();
        sub.param_chunk_visible_amps
            .clone_from(&self.param_chunk_visible_amps);
        sub.types_over_terms
            .extend(self.types_over_terms.iter().cloned());
        sub.lexical_type_shadows
            .extend(self.lexical_type_shadows.iter().cloned());
        sub.use_declared_names
            .extend(self.use_declared_names.iter().cloned());
        sub.lexical_types_in_scope
            .extend(self.lexical_types_in_scope.iter().cloned());
    }

    /// The names the routines around code nested here declare: what the
    /// routines further out declare, and, when this code is itself a routine
    /// (or inside one), its own locals and the scopes open around the site.
    /// Those that a package body open here declares nearer are left out.
    // Cost: O(n), n = the names returned; in a package body one look-up in its
    // variables for each.
    pub fn routine_scoped_names_here(&self) -> impl Iterator<Item = &String> {
        let own = (self.is_routine || self.lexically_in_routine) && !self.is_mainline;
        let own_scopes = own.then(|| {
            self.local_map.keys().chain(
                self.local_scopes
                    .iter()
                    .flat_map(|frame| frame.all_declared_names()),
            )
        });
        self.routine_scoped_names
            .iter()
            .chain(own_scopes.into_iter().flatten())
            .filter(|name| !self.package_body_has(name))
    }

    /// The names that a block standing in a class body, also one of a loop or a
    /// branch there, declares around code nested here, of those the body
    /// declares too: the package store holds the body's variable
    /// (`CompiledCode::body_block_free`).
    // Cost: O(n * s), n = the names declared around the site, s = open scopes;
    // O(1) outside such a block.
    pub(super) fn body_block_names_here(&self) -> impl Iterator<Item = &String> {
        let in_closure = self.is_closure_block
            && !self.lexically_in_routine
            && !self.package_body_lexicals.is_empty();
        let blocks = if self.body_statement_is_block || in_closure {
            Some(0)
        } else if self.body_statement_unit {
            let around = self.own_body_scopes();
            self.local_scopes
                .iter()
                .skip(around)
                .position(|frame| !frame.no_block)
                .map(|at| {
                    // The parameter of an `if` belongs to the block inside its
                    // scope; the outermost scope is the statement's.
                    let params = self.local_scopes[around.max(1)..(around + at).max(1)]
                        .iter()
                        .rev()
                        .take_while(|frame| frame.no_block)
                        .count();
                    around + at - params
                })
        } else {
            self.split_body_scopes
                .filter(|open| *open < self.local_scopes.len())
        };
        let own = blocks.map(|first| {
            let whole = (self.body_statement_is_block || in_closure).then(|| self.local_map.keys());
            whole
                .into_iter()
                .flatten()
                .chain(
                    self.local_scopes[first..]
                        .iter()
                        .flat_map(|frame| frame.all_declared_names()),
                )
                // The parameter of a `for`, which can have no slot.
                .chain(&self.for_param_names)
                .filter(|name| {
                    self.package_body_lexicals.contains(name.as_str())
                        || self.enclosing_package_ours.contains(name.as_str())
                        || self.package_body_terms.contains(name.as_str())
                        // An `our` of the file is found through its package.
                        || self
                            .unit_our_names
                            .as_ref()
                            .is_some_and(|ours| ours.contains(name.as_str()))
                })
                // An `our` or a constant of the block is in the store itself.
                .filter(move |name| {
                    self.local_scopes[first..]
                        .iter()
                        .rev()
                        .find(|frame| frame.declares(name))
                        .is_none_or(|frame| !frame.declares_our(name))
                })
        });
        self.body_block_names
            .iter()
            .chain(own.into_iter().flatten())
    }

    /// Fill `CompiledCode::routine_scoped_free`: the free variables of the
    /// code being compiled that an enclosing routine declares
    /// (`routine_scoped_names`). Run once the code's free variables are final.
    // Cost: O(f), f = the code's free variables.
    pub fn record_routine_scoped_free(&mut self) {
        self.record_my_over_our();
        self.code.written_packages = self.written_packages(&self.code);
        self.record_writable_free_scalars();
        self.note_nearer_free();
    }

    /// The part of [`Self::record_routine_scoped_free`] that tells which
    /// scope's variable a free name means.
    // Cost: O(f), f = the code's free variables.
    pub fn note_nearer_free(&mut self) {
        if !self.body_block_names.is_empty() {
            let names = &self.body_block_names;
            // A routine in the block that declares the name too is nearer.
            let nearer = &self.routine_scoped_names;
            self.code.body_block_free = self
                .code
                .free_var_syms
                .iter()
                .filter(|sym| sym.with_str(|n| names.contains(n) && !nearer.contains(n)))
                .copied()
                .collect();
        }
        for name in &self.evalled_block_names {
            let sym = Symbol::intern(name);
            if !self.code.body_block_free.contains(&sym) {
                self.code.body_block_free.push(sym);
            }
        }
        if self.routine_scoped_names.is_empty() {
            return;
        }
        let names = &self.routine_scoped_names;
        self.code.routine_scoped_free = self
            .code
            .free_var_syms
            .iter()
            .filter(|sym| sym.with_str(|n| names.contains(n)))
            .copied()
            .collect();
    }

    /// Record a named sub declared in this scope in
    /// [`Compiler::lexical_sub_free_vars`]. Only a sub declared inside a
    /// routine body is recorded: a mainline or bare-block sub already resolves
    /// its free variables lexically (ADR-0024), and a routine-nested one is
    /// the case ADR-0024 leaves on dynamic resolution.
    pub fn record_lexical_sub_free_vars(
        &mut self,
        name: &str,
        free: Vec<Symbol>,
        written: Vec<Symbol>,
    ) {
        if !self.binds_lexsub_free_vars() || name.contains("::") {
            return;
        }
        std::rc::Rc::make_mut(&mut self.lexical_sub_written_vars)
            .insert(Symbol::intern(name), written);
        std::rc::Rc::make_mut(&mut self.lexical_sub_free_vars).insert(Symbol::intern(name), free);
    }

    /// A call to a lexically visible routine-nested sub (see
    /// [`Compiler::lexical_sub_free_vars`]): add the callee's free variables
    /// to this code's capture set, so a closure that outlives the declaring
    /// routine carries them to the call.
    pub fn fold_lexical_sub_free_vars(&mut self, name: &Symbol) {
        if let Some(free) = self.lexical_sub_free_vars.get(name)
            && !free.is_empty()
        {
            self.code.nested_routine_free_reads.push(free.clone());
        }
        if let Some(written) = self.lexical_sub_written_vars.get(name)
            && !written.is_empty()
        {
            self.code.nested_routine_free_writes.push(written.clone());
        }
    }

    /// Bake the scope chain visible right here into the code chunk, and return
    /// the index the reading opcode carries.
    ///
    /// Only the indirect spelling `$::($name)::x` needs this — see
    /// [`lex_scope::LexScopeChain`]. It is emitted per symbolic-deref site, which
    /// is a construct that appears a handful of times in a program at most.
    fn bake_lex_scope_chain(&mut self) -> u32 {
        let chain = lex_scope::LexScopeChain::new(
            self.full_scope_chain()
                .into_iter()
                .map(std::rc::Rc::unwrap_or_clone)
                .collect(),
            self.local_map.clone(),
            self.unit_root_index(),
            self.in_immediate_block(),
        );
        self.code.add_lex_scope_chain(chain)
    }

    /// Record the compiler-authoritative positional-parameter → local-slot map
    /// into `code.param_local_slots`, so the VM's `precompute_param_local_slots`
    /// need not re-resolve parameter names by searching `locals` (§1.5).
    ///
    /// Must be called immediately after the parameter `alloc_local` loops and
    /// BEFORE the body is compiled: at that point `local_map[name]` is exactly the
    /// parameter's slot. (Once §1.4 gives a shadowing body `my $x` its own slot,
    /// `local_map` for that name would move; recording here captures the parameter
    /// binding slot unambiguously.) The order and filtering mirror
    /// `CompiledFunction::precompute_param_local_slots`: positional `param_defs`
    /// (skipping `named`), or `params` when `param_defs` is empty; a name with no
    /// allocated slot (e.g. an anonymous `$`) is skipped.
    fn record_param_local_slots(&mut self, params: &[String], param_defs: &[crate::ast::ParamDef]) {
        let mut slots: Vec<u32> = Vec::new();
        if !param_defs.is_empty() {
            for pd in param_defs {
                if pd.named {
                    continue;
                }
                let key = pd.storage_name();
                if let Some(&slot) = self.local_map.get(key.as_ref()) {
                    slots.push(slot);
                }
            }
        } else {
            let declares_self = crate::ast::param_names_declare_self_lexical(params);
            for param in params {
                let key = if declares_self && param == "self" {
                    crate::env::LEX_SELF
                } else {
                    param
                };
                if let Some(&slot) = self.local_map.get(key) {
                    slots.push(slot);
                }
            }
        }
        self.code.param_local_slots = slots;
    }

    /// Designated entry point for a genuine `my`/`state`/`our` DECLARATION.
    ///
    /// **Groundwork, currently behavior-preserving.** It resolves the slot exactly
    /// like [`Self::alloc_local`] (get-or-create), so a nested-block `my $x` still shares
    /// the outer `$x`'s slot — today's shadowing correctness continues to rely on
    /// the runtime env restore (`BlockScope`). The only new work is recording the
    /// declared name in the innermost [`local_scopes`](Self::local_scopes) frame.
    ///
    /// The real §1.4 fix — giving a shadow its own fresh slot and restoring the
    /// outer binding on scope exit — is deliberately NOT done here: it produces
    /// duplicate names in `code.locals`, which the VM's ~40 by-name runtime slot
    /// resolvers (`find_local_slot`, the RMW writeback chokepoint, `SmartMatchExpr`,
    /// `:=`-bind, the env↔slot coherence sweeps, …) cannot disambiguate. Landing it
    /// soundly requires removing name-based runtime slot resolution (§1.5) together
    /// with the env↔slot dual store (§1.3). This scaffolding — the per-block
    /// push/pop plumbing and the single declaration entry point — is the substrate
    /// that campaign builds on. See docs/archive/analysis-2026-09.md §1.4.
    fn declare_local(&mut self, name: &str) -> u32 {
        let slot = self.declare_local_slot(name);
        // The slot of a sibling block's variable, whose type is not this one's.
        if self
            .rebindable_typed_params
            .get(name)
            .is_some_and(|(_, typed)| *typed == Some(slot))
        {
            self.rebindable_typed_params.remove(name);
        }
        slot
    }

    /// The slot [`Self::declare_local`] gives `name`.
    fn declare_local_slot(&mut self, name: &str) -> u32 {
        if !shadow_slots_active() {
            // DEFAULT build: behavior-preserving. Resolve like `alloc_local`
            // (get-or-create by name); a nested `my $x` shares the outer slot.
            let slot = self.alloc_local(name);
            if let Some(frame) = self.local_scopes.last_mut().map(std::rc::Rc::make_mut) {
                frame.entry(name.to_string()).or_insert(None);
            }
            return slot;
        }
        // §1.4 shadow-slot activation (gated by `MUTSU_SHADOW_SLOTS`).
        //
        // - Same-scope redeclaration (`my $x; my $x`) reuses the existing slot.
        // - A name declared in an ACTIVE ENCLOSING (ancestor) scope is a genuine
        //   shadow: give it a fresh slot (a second `code.locals` entry with the
        //   same name) and record the outer slot to restore on scope exit.
        // - Otherwise (a first declaration, OR a name left in the monotonic
        //   `local_map` only by an already-popped SIBLING block) allocate normally
        //   via `alloc_local` — reusing the sibling's slot. This is the crux: a
        //   shadow must be gated on an active ancestor frame, NOT on mere presence
        //   in `local_map`. `local_map` retains popped-sibling names so the runtime
        //   out-of-scope machinery keeps working; treating such a leaked name as a
        //   shadow would mint a spurious duplicate `code.locals` entry that
        //   corrupts every by-name (`position`/`rposition`) writeback resolver
        //   (`\($a)` write-through, rw-arg, undefine, …) reading the wrong slot.
        let in_current_scope = self
            .local_scopes
            .last()
            .is_some_and(|f| f.contains_key(name));
        // A split package body's scope names variables that have no slot
        // (`compile_package_runtime_body`).
        if in_current_scope && let Some(&slot) = self.local_map.get(name) {
            return slot;
        }
        let is_ancestor_shadow = {
            let n = self.local_scopes.len();
            n >= 2
                && self.local_scopes[..n - 1]
                    .iter()
                    .any(|f| f.contains_key(name))
        };
        if !is_ancestor_shadow
            && self.local_map.contains_key(name)
            && let Some(slot) = self.slots_before_state.remove(name)
        {
            self.local_map.insert(name.to_string(), slot);
        }
        let prev = self.local_map.get(name).copied();
        let slot = if is_ancestor_shadow {
            self.alloc_fresh_local(name)
        } else {
            self.alloc_local(name)
        };
        let in_block = self.in_inline_block();
        if let Some(desc) = self.code.binding_descs.get_mut(slot as usize) {
            desc.flags
                .note_declaration_scope(prev != Some(slot), in_block);
        }
        if is_ancestor_shadow
            && let Some(outer) = prev
            && outer != u32::MAX
        {
            self.code.shadowed_slots.push((slot, outer));
        }
        // A slot reached by a second declaring scope is one two independent
        // bindings take turns owning. Record it so ADR-0024's block-scope
        // capture declines to box it — see `CompiledCode::multi_scope_slots`.
        if !is_ancestor_shadow && prev == Some(slot) {
            self.code.multi_scope_slots.insert(slot);
        }
        self.declared_slots.insert(slot);
        let shadows_enclosing_frame = prev.is_none()
            && (self.enclosing_scope_may_declare(name)
                || self.by_name_for_params.iter().any(|p| p == name));
        if let Some(frame) = self.local_scopes.last_mut().map(std::rc::Rc::make_mut) {
            // Only a genuine ancestor shadow needs the outer slot restored on exit.
            frame.insert(
                name.to_string(),
                if is_ancestor_shadow {
                    prev
                } else if shadows_enclosing_frame {
                    // Cross-frame shadow: no outer slot exists in this chunk
                    // (a routine's outer lexical, or an enclosing `for`'s
                    // by-name loop parameter).
                    // u32::MAX is a compile-time-only sentinel telling scope exit
                    // to remove the dead child mapping and resume GetGlobal.
                    Some(u32::MAX)
                } else {
                    None
                },
            );
        }
        slot
    }

    /// Declaration entry point for a routine/block PARAMETER.
    ///
    /// Slot allocation is plain [`Self::alloc_local`], exactly as before; the added work
    /// is recording the name in the innermost [`local_scopes`](Self::local_scopes) frame, because a
    /// parameter *is* a declaration of its routine's scope. `OUTER::` resolution
    /// asks that question directly ("does the target scope declare this name?"),
    /// and a signature binding must answer yes: `sub f($p) { { $OUTER::p } }` sees
    /// 42. Plain [`Self::alloc_local`] deliberately does NOT record, since it is also how
    /// a *free* variable and compiler temporaries get a slot, and a free variable
    /// mentioned in a body is not a declaration of it (raku: `my $y = 7;
    /// sub f { say $y; { say $OUTER::y } }` prints 7 then Nil).
    /// Record `pd` in `CompiledCode::readonly_code_params` when it is an
    /// `&`-parameter or a plain `$`-scalar parameter whose binding nothing can
    /// change: no `is copy`, `is rw` or `is raw`.
    ///
    /// A scalar parameter is included so that a closure created in the routine
    /// (`$!lock.protect: { ... $id ... }`) captures THIS invocation's value
    /// rather than resolving the name later: a thread cloned while a caller
    /// held a shared cell under the same name would otherwise answer that
    /// cell's stale value (#15625).
    fn note_readonly_code_param(&mut self, pd: &crate::ast::ParamDef) {
        let plain_scalar = !pd.sigilless
            && !pd.slurpy
            && !pd.double_slurpy
            && pd.name != "_"
            && pd
                .name
                .chars()
                .next()
                .is_some_and(|c| c.is_alphabetic() || c == '_');
        if (pd.name.starts_with('&') || plain_scalar)
            && !pd
                .traits
                .iter()
                .any(|t| matches!(t.as_str(), "copy" | "rw" | "raw"))
        {
            self.code
                .readonly_code_params
                .insert(Symbol::intern(&pd.name));
        }
    }

    /// The entries of a routine's plain `params` name list that are not
    /// sigilless parameters. A sigilless `\x` is spelled `x` there too, but
    /// its slot is declared under its term key from its `ParamDef`
    /// ([`crate::ast::ParamDef::storage_name`], ADR-12441); declaring the
    /// spelling as well would hand a same-named `$x` an orphan slot.
    // Cost: O(p * d), p = params, d = param_defs.
    fn non_term_param_names<'a>(
        params: &'a [String],
        param_defs: &'a [crate::ast::ParamDef],
    ) -> impl Iterator<Item = &'a String> + 'a {
        params
            .iter()
            .filter(move |p| !param_defs.iter().any(|pd| pd.sigilless && pd.name == **p))
    }

    fn declare_param(&mut self, name: &str) -> u32 {
        let slot = self.alloc_local(name);
        if let Some(frame) = self.local_scopes.last_mut().map(std::rc::Rc::make_mut) {
            frame.entry(name.to_string()).or_insert(None);
        }
        // Record the name as a parameter of this code object: a binding the
        // CALLER creates fresh on every invocation, which is why it must never
        // reach the name-keyed cross-thread lane. See `CompiledCode::param_locals`.
        self.code.param_locals.insert(Symbol::intern(name));
        slot
    }

    /// True when a signature declares a parameter the *source* spelled `$self` —
    /// an explicit invocant or an ordinary positional, but not a synthesized
    /// anonymous invocant. Its slot is the reserved [`crate::env::LEX_SELF`]
    /// lexical ([`crate::ast::ParamDef::declares_self_lexical`], ADR-0061).
    pub fn signature_declares_self(params: &[String], param_defs: &[crate::ast::ParamDef]) -> bool {
        crate::ast::signature_declares_self_lexical(param_defs)
            // The legacy binding path only: a single pointy-block parameter
            // (`-> $self { }`) arrives as a bare name with no `ParamDef` at all.
            || (param_defs.is_empty() && crate::ast::param_names_declare_self_lexical(params))
    }

    /// Emit a read of `bare` from the scope `depth` levels out (`$OUTER::x`,
    /// `OUTER::<$x>`, and their `OUTER::OUTER::` chains).
    fn emit_outer_var_access(&mut self, bare: String, depth: usize) {
        self.code.names_enclosing_scope = true;
        let depth = self.written_outer_depth(&bare, depth);
        self.emit_outer_scope_read(bare, depth);
    }

    /// Emit a read of `bare` from the scope `depth` out in the compiler's
    /// scope chain.
    fn emit_outer_scope_read(&mut self, bare: String, depth: usize) {
        if self.outer_is_setting(depth) {
            // The unit mainline's `OUTER::` is outside the unit: none of the
            // program's lexicals is there, and rakudo answers Nil (#17898).
            let idx = self.code.add_constant(Value::NIL);
            self.code.emit(OpCode::LoadConst(idx));
            return;
        }
        // A type the target scope declares is a compile-time constant: the
        // type object of that very declaration (#18213).
        if let Some(registered) = self.outer_declared_type(&bare, depth) {
            let idx = self
                .code
                .add_constant(Value::package(Symbol::intern(&registered)));
            self.code.emit(OpCode::LoadConst(idx));
            return;
        }
        if self.emit_outer_scope_word(&bare, depth)
            || self.try_emit_visible_outer_read(&bare, depth)
            || self.try_emit_outer_capture_read(&bare, depth)
            || self.emit_later_decl_read(&bare, depth)
        {
            return;
        }
        let res = lex_scope::resolve_outer(&self.full_scope_chain(), &self.local_map, &bare, depth);
        self.emit_outer_resolution(bare, res);
    }

    /// Emit a read of `bare` via `OUTERS::` ("Symbols in any outer lexical scope").
    /// Immediate-block `CALLERS::<name>` (and `$CALLERS::name`): the block's
    /// callers are its lexical outers, then the enclosing routine's callers.
    /// Under 6.e a name no outer scope declares is searched in the routine's
    /// callers at run time (#18836); otherwise this is the `OUTERS::` walk.
    // Cost: O(s), s = enclosing lexical scopes.
    pub(super) fn emit_block_callers_var_access(&mut self, bare: String) {
        if self.outers_declaring_depth(&bare).is_none()
            && self.is_routine
            && crate::parser::current_language_version_starts_with("6.e")
        {
            let cascade = Self::callers_name_cascades(&bare);
            let name_idx = self.code.add_constant(Value::str(bare));
            self.code.emit(OpCode::GetCallersVar {
                name_idx,
                depth: 1,
                cascade,
            });
            return;
        }
        self.emit_outers_var_access(bare);
    }

    pub(super) fn emit_outers_var_access(&mut self, bare: String) {
        self.code.names_enclosing_scope = true;
        if self.outers_declaring_depth(&bare).is_none() && self.emit_outers_scope_word(&bare) {
            return;
        }
        self.emit_enclosing_params_access(bare);
    }

    /// [`Self::emit_outers_var_access`] for the `@_` or `%_` of the routine
    /// around the code. The program did not name that scope: a `.map` body
    /// compiled again on its own finds it in the env.
    // Cost: O(s), s = scopes in the chain.
    pub(super) fn emit_enclosing_params_access(&mut self, bare: String) {
        // The nearest enclosing scope that declares the name is an `OUTER::`
        // at that depth, so a binding of an enclosing frame that this frame
        // shadows is read through the same capture `OUTER::` uses.
        if let Some(depth) = self.outers_declaring_depth(&bare)
            && self.try_emit_outer_capture_read(&bare, depth)
        {
            return;
        }
        let res = lex_scope::resolve_outers(&self.full_scope_chain(), &self.local_map, &bare);
        self.emit_outer_resolution(bare, res);
    }

    /// Emit a read of `bare` via `UNIT::` (the compilation unit's outermost
    /// lexical scope): `$UNIT::x`, `UNIT::<$x>`.
    fn emit_unit_var_access(&mut self, bare: String) {
        self.code.names_enclosing_scope = true;
        if let Some(unit_depth) = self.unit_scope_depth()
            && self.later_declaring_scope(&bare, unit_depth).is_some()
            && self.emit_enclosing_frame_capture(&bare, unit_depth)
        {
            return;
        }
        // From a nested scope it is the `OUTER::` that many scopes out.
        if let Some(depth) = self.unit_scope_depth().filter(|depth| *depth > 0) {
            self.emit_outer_scope_read(bare, depth);
            return;
        }
        if self.unit_scope_depth() == Some(0) && self.emit_outer_scope_word(&bare, 0) {
            return;
        }
        let res = lex_scope::resolve_unit(
            &self.full_scope_chain(),
            &self.local_map,
            &bare,
            self.unit_root_index(),
        );
        self.emit_outer_resolution(bare, res);
    }

    /// Emit the read [`lex_scope`] resolved to. A scope that does not declare the
    /// name is settled here as a constant Nil rather than handed to the runtime:
    /// `OUTER` names exactly one scope, and "does that scope declare it?" is a
    /// lexical question the VM has no sound way to re-ask (see
    /// [`lex_scope::LexScopeChain`]).
    fn emit_outer_resolution(&mut self, bare: String, res: lex_scope::OuterResolution) {
        match res {
            lex_scope::OuterResolution::NotDeclared => {
                let idx = self.code.add_constant(Value::NIL);
                self.code.emit(OpCode::LoadConst(idx));
            }
            lex_scope::OuterResolution::Read { depth, slot } => {
                let name_idx = self.code.add_constant(Value::str(bare));
                self.code.emit(OpCode::GetOuterVar {
                    name_idx,
                    depth: depth as u32,
                    slot,
                });
            }
        }
    }

    /// Compile this unit as an `EVAL`'d compilation unit's mainline.
    ///
    /// Rakudo does not splice an EVAL'd unit straight into the invoking scope: it
    /// runs the compiled unit behind wrapper scopes that hold no user lexicals, so
    /// `OUTER::` from EVAL'd mainline code finds nothing (`EVAL 'OUTER::.keys'` is
    /// empty, and `my $y = 7; { say EVAL(q{OUTER::<$y>}) }` is Nil even though `$y`
    /// is right there in the invoking block). Model that by giving the unit an
    /// empty enclosing scope frame: the unit's own declarations then land one frame
    /// in, and an `OUTER::` reaching past them lands on the empty wrapper -- Nil,
    /// exactly as raku reports. Plain (unqualified) lookups are unaffected: they
    /// resolve through the runtime env, which EVAL still shares with its caller, so
    /// `my $z = 3; { say EVAL(q{$z}) }` still prints 3.
    ///
    /// This is the lexical-axis twin of [`Interpreter::push_eval_caller_frames`](crate::runtime::Interpreter::push_eval_caller_frames),
    /// which already models the same layout on the caller axis for `CALLER::`.
    /// Let this (EVAL) unit assign the `my &name` code variables the static
    /// scopes around its `EVAL` call declare (`names`, the calling chunk's
    /// `CompiledCode::eval_scopes`): `&h = { ... }` on such a name
    /// stores into the caller's container instead of being the read-only
    /// store a routine name gets (#13657).
    // Cost: O(n), n = `names`.
    pub fn seed_eval_caller_code_vars<'a>(&mut self, names: impl Iterator<Item = &'a str>) {
        self.enclosing_local_names
            .extend(names.filter(|n| n.starts_with('&')).map(str::to_string));
    }

    pub fn mark_as_eval_unit(&mut self) {
        self.in_eval_unit = true;
        self.in_eval_lineage = true;
        self.unit_tail_on_stack = true;
        self.push_local_scope();
        // The EVAL'd unit's declarations now land in this freshly-pushed frame,
        // so it — not the empty wrapper below it — is the unit's `UNIT::` root.
        self.unit_root_scope = self.local_scopes.len() - 1;
    }

    /// Whether `OUTER::` at `depth` from the code being compiled names the
    /// setting: the code is a unit's own mainline (not a routine, closure or
    /// `EVAL`, whose outer scopes live outside this compilation) and `depth`
    /// reaches past its outermost scope.
    // Cost: O(1).
    fn outer_is_setting(&self, depth: usize) -> bool {
        !self.in_eval_unit
            && !self.is_routine
            && self.enclosing_scopes.is_empty()
            && self.unit_root_scope == 0
            && depth >= self.local_scopes.len()
    }

    /// The index, in the full (enclosing ++ local) scope chain, of this
    /// compilation unit's outermost scope — the scope `UNIT::` resolves against.
    // Cost: O(1).
    fn unit_root_index(&self) -> usize {
        if self.enclosing_scopes.is_empty() {
            self.unit_root_scope
        } else {
            self.enclosing_unit_root
        }
    }

    /// True when the site currently being compiled sits inside an *immediate*
    /// block (a bare block / `if` / `for` / `while` body run in place), i.e. at
    /// least one lexical scope has been pushed above this compilation's own
    /// routine/closure/unit boundary. Such a block never pushes a runtime call
    /// frame, and in Raku its dynamic caller IS its lexical parent — so a
    /// `CALLER::` here resolves lexically (`OUTER::`) rather than against the
    /// runtime call stack. `unit_root_scope` accounts for an `EVAL` wrapper frame
    /// so an EVAL'd mainline (no block of its own) is not mistaken for one.
    fn in_immediate_block(&self) -> bool {
        self.local_scopes.len() > self.unit_root_scope + 1 + self.routine_body_extra_scopes
    }

    /// Emit a `CALLER::` read that resolves lexically (immediate-block context):
    /// `OUTER::`-style slot resolution plus the `CALLER::` dynamic-ness check.
    /// A target scope that does not declare the name is a quiet Nil, matching both
    /// `OUTER::` and raku's absent-`CALLER::` behavior.
    fn emit_caller_outer_var_access(&mut self, bare: String, depth: usize) {
        let res = lex_scope::resolve_outer(&self.full_scope_chain(), &self.local_map, &bare, depth);
        match res {
            lex_scope::OuterResolution::NotDeclared => {
                let idx = self.code.add_constant(Value::NIL);
                self.code.emit(OpCode::LoadConst(idx));
            }
            lex_scope::OuterResolution::Read { depth, slot } => {
                let name_idx = self.code.add_constant(Value::str(bare));
                self.code.emit(OpCode::GetCallerOuterVar {
                    name_idx,
                    depth: depth as u32,
                    slot,
                });
            }
        }
    }

    /// Enter a nested lexical scope for local-slot allocation. Paired with
    /// [`Self::pop_local_scope`]; driven by the block-boundary hooks
    /// (`push_dynamic_scope_lexical`/`pop_dynamic_scope_lexical`).
    fn push_local_scope(&mut self) {
        let mut frame = self.pending_scope_frame.take().unwrap_or_default();
        frame.first_op.get_or_insert(self.code.ops.len() as u32);
        self.local_scopes.push(std::rc::Rc::new(frame));
    }

    /// A number that tells the lexical scopes of this code object apart: where
    /// the innermost one starts and how deep it is.
    // Cost: O(1).
    fn lexical_scope_number(&self) -> u32 {
        let start = self.local_scopes.last().and_then(|frame| frame.first_op);
        let depth = self.local_scopes.len() as u32;
        start.map_or(0, |start| start.wrapping_add(1)) ^ (depth << 24)
    }

    /// Leave the innermost lexical scope. Behavior-preserving today: it only drops
    /// the scope frame. When the §1.4/§1.5/§1.3 campaign gives shadows distinct
    /// slots, this is where a `Some(prev)` entry will restore the outer binding in
    /// `local_map` (see [`Self::declare_local`]).
    fn pop_local_scope(&mut self) {
        self.bake_static_views_closing(self.local_scopes.len().saturating_sub(1));
        let Some(frame) = self.local_scopes.pop() else {
            return;
        };
        let frame = std::rc::Rc::unwrap_or_clone(frame);
        let depth = self.local_scopes.len();
        self.finish_block_lexical_routines(depth + 1);
        self.note_block_shadow_ranges(&frame);
        // A nested block of the unit (the popped frame sat above its root).
        if !self.in_lexical_scope && depth > self.unit_root_scope {
            self.unit_block_lexicals.extend(frame.keys().cloned());
            // The keys of the block's enums, under the key the env has them by.
            self.unit_block_lexicals.extend(
                frame
                    .enum_key_names()
                    .map(|key| format!("{}{key}", crate::meta_ns::ENUM_BARE_PREFIX)),
            );
            // ADR-20766: the block's lexical types (`my class`/`my role`)
            // are block-only names too, under the bare spelling and the
            // type-only key, so a unit-level routine does not resolve its
            // free type name to them.
            for &(level, name) in &self.block_lexical_type_decls {
                if level == depth + 1 {
                    self.unit_block_lexicals.insert(name.resolve());
                    self.unit_block_lexicals
                        .insert(crate::term_names::lexical_type_key_sym(name).resolve());
                    self.unit_block_lexical_types.insert(name.resolve());
                }
            }
            // So are the block's `my subset`s and `my enum`s.
            for &(level, name) in &self.block_lexical_subset_decls {
                if level == depth + 1 {
                    self.unit_block_lexicals.insert(name.resolve());
                    self.unit_block_lexicals
                        .insert(crate::term_names::lexical_type_key_sym(name).resolve());
                    self.unit_block_lexical_types.insert(name.resolve());
                }
            }
        }
        self.import_scope_levels.retain(|&level| level <= depth);
        self.scope_routine_decls
            .retain(|&(level, _)| level <= depth);
        self.block_lexsub_decls.retain(|&(level, _)| level <= depth);
        self.hidden_lexsub_decls
            .retain(|&(level, _)| level <= depth);
        self.scope_multi_decls.retain(|&(level, _)| level <= depth);
        self.scope_rule_decls.retain(|&(level, _)| level <= depth);
        self.block_lexical_type_decls
            .retain(|&(level, _)| level <= depth);
        self.block_lexical_subset_decls
            .retain(|&(level, _)| level <= depth);
        if !shadow_slots_active() {
            // DEFAULT build: behavior-preserving no-op (frame already dropped).
            return;
        }
        // §1.4 shadow-slot activation: restore the outer binding for every name
        // this scope shadowed. A `None` entry was a first declaration in this
        // scope; leave its slot in `local_map` (monotonic, matching the default
        // build) so a later reference still resolves to a slot and the runtime
        // `block_declared_vars` machinery keeps enforcing out-of-scope errors.
        for (name, prev) in frame {
            if let Some(outer_slot) = prev {
                if outer_slot == u32::MAX {
                    if let Some(slot) = self.local_map.remove(&name) {
                        self.code.hiding_block_slots.insert(slot);
                    }
                    if name.starts_with('&') {
                        self.closed_code_vars.insert(name);
                    }
                } else {
                    self.local_map.insert(name, outer_slot);
                }
            } else if matches!(name.as_str(), "/" | "@_" | "%_") {
                // These need no declaration, so no undeclared-variable check
                // speaks for them: after the scope `$/` is the routine's own
                // again, which has no slot here, and a block that reads `@_`
                // or `%_` takes it as its own slurpy.
                self.local_map.remove(&name);
            }
        }
    }

    /// The initializer of the `i`th name of `my (...) = LIST` as an expression
    /// that is `Nil` past the end of the list: the staging array reads `Any`
    /// there, which is no reset for a `&` variable.
    // Cost: O(1).
    fn destructured_element_or_nil(expr: &Expr) -> Option<Expr> {
        let Expr::Index { target, index, .. } = expr else {
            return None;
        };
        let (Expr::ArrayVar(name), Expr::Literal(lit)) = (target.as_ref(), index.as_ref()) else {
            return None;
        };
        if !crate::ast::signature_decl::is_staging_name(name)
            || !matches!(lit.view(), crate::ast::LitView::Int(_))
        {
            return None;
        }
        Some(Expr::Ternary {
            cond: Box::new(Expr::Binary {
                left: index.clone(),
                op: TokenKind::Lt,
                right: target.clone(),
                form: crate::ast::BinaryForm::Infix,
            }),
            then_expr: Box::new(expr.clone()),
            else_expr: Box::new(Expr::Literal(crate::ast::Literal::NIL)),
        })
    }

    /// Emit the check that an untyped `&` variable is given a Callable, before
    /// the store of the value on top of the stack. Nothing for a value that is
    /// written as code.
    // Cost: O(1).
    fn emit_code_var_check(&mut self, name: &str, rhs: &Expr, store: CodeVarStore) {
        // The value of a `proto method` term is `Mu` while its class is being
        // built, where rakudo has the method.
        let is_proto_method_term = matches!(rhs, Expr::DoStmt(stmt)
            if matches!(**stmt, Stmt::ProtoDecl { is_method: true, .. }));
        if !name.starts_with('&')
            || is_proto_method_term
            // An accessor call checks its own argument.
            || name.starts_with("&.")
            // A stash entry (`OUR::<&f> := 42`) holds anything.
            || name[1..]
                .split_once("::")
                .is_some_and(|(package, _)| crate::compile_shared::is_pseudo_package_name(package))
            // An attribute may be declared with a return type
            // (`has Int &!x`), which code is checked against too.
            || !name.starts_with("&!") && matches!(
                rhs,
                Expr::AnonSub { .. }
                    | Expr::AnonSubParams { .. }
                    | Expr::Lambda { .. }
                    | Expr::CodeVar(_)
            )
        {
            return;
        }
        let name_idx = self.code.add_constant(Value::str(name.to_string()));
        self.code
            .emit(OpCode::CheckCodeVarValue { name_idx, store });
    }

    fn emit_set_named_var(&mut self, name: &str) {
        if let Some(&slot) = self.local_map.get(name) {
            self.code.emit(OpCode::SetLocal(slot));
        } else if name.starts_with('!') && name.len() > 1 {
            let slot = self.alloc_local(name);
            self.code.emit(OpCode::SetLocal(slot));
        } else {
            self.note_shadowed_outer_capture(name, true);
            self.emit_variable_store_by_name(name);
        }
    }

    /// An enclosing frame's lexical reached by name where this chunk has a
    /// same-named local only in a nested block (`my $b = 99; sub f { say $b;
    /// { my $b = 3 }; $b = 1 }`): the local hides the name from
    /// `compute_free_vars`, so the capture is forced (#13391), in a routine
    /// and a closure body alike; a closure's exit writeback leaves the
    /// block-local slot of a forced name alone (#13396). Only an actual
    /// by-name read or write forces it, so a chunk that merely declares the
    /// name never shares the outer cell. A read inside a `for` loop whose
    /// by-name parameter has the name is the parameter, so it forces nothing;
    /// one after the loop is the outer lexical again (#13420).
    // Cost: O(p), p = by-name `for` parameters of the loops being compiled.
    pub(super) fn note_shadowed_outer_capture(&mut self, name: &str, writes: bool) {
        if self.enclosing_local_names.contains(name)
            && !self.by_name_for_params.iter().any(|p| p == name)
        {
            self.note_forced_outer_scalar_capture(name, writes);
        }
    }

    /// Compile a routine whose declaring scopes are not in view (the runtime
    /// compiles a routine it registers ahead of the mainline from the
    /// definition alone). A name used outside the nested block that declares
    /// it is then taken for one of theirs: `module G { my $l; sub f { { my $l
    /// = 5 }; $l = 3 } }` writes the module's `$l` (#23556).
    // Cost: O(1).
    pub fn set_detached_from_scopes(&mut self) {
        self.detached_from_scopes = true;
    }

    /// Whether a scope around the code being compiled declares `name`, or may
    /// declare it for all this compile can tell.
    // Cost: as `EnclosingNames::contains`.
    pub(super) fn enclosing_scope_may_declare(&self, name: &str) -> bool {
        if self.modified_statement_names.contains(name) {
            return false;
        }
        // A statement of a class body is compiled apart from the scopes around
        // it.
        self.detached_from_scopes
            || self.body_statement_unit
            || self.enclosing_local_names.contains(name)
            || self.declares_in_routine() && self.package_scope_declares(name)
            || self.outside_eval_scope_declares(name)
    }

    /// Whether the body of the package around the routine compiled here, or a
    /// block in that body, declares `name`. For code of the body itself this is
    /// the declaration, and no scope around it.
    // Cost: O(h), h = the names around a hoisted method.
    fn package_scope_declares(&self, name: &str) -> bool {
        self.body_block_names.contains(name)
            || self
                .unit_our_names
                .as_ref()
                .is_some_and(|ours| ours.contains(name))
            || self.hoisted_from_names.iter().any(|known| known == name)
    }

    /// Whether a scope around the `EVAL` of this unit declares the variable
    /// `name`.
    // Cost: O(log n), n = the names around it.
    fn outside_eval_scope_declares(&self, name: &str) -> bool {
        self.outside_eval_names
            .binary_search_by(|outside| outside.as_str().cmp(name))
            .is_ok()
    }

    /// `names`, sorted, are the variables of the scopes around the `EVAL` of
    /// this unit, or those that a block compiled apart from its scopes hides.
    // Cost: O(n), n = the names, which are copied.
    pub fn seed_outside_eval_names(&mut self, names: &[String]) {
        self.outside_eval_names = names.into();
    }

    /// A block scope closes: record where each name it declared was visible,
    /// for the names an enclosing frame declares too. An op outside that range
    /// that names one names the enclosing frame's variable, though the chunk
    /// has a local called so (`sub f { { my $x = 3 }; $x++ }`):
    /// `CompiledCode::force_shadowed_outer_captures`.
    // Cost: O(n * (d + f)), n = names the scope declares, then as
    // `EnclosingNames::contains`.
    fn note_block_shadow_ranges(&mut self, frame: &lex_scope::ScopeFrame) {
        let start = frame.first_op.unwrap_or(0);
        let end = self.code.ops.len() as u32;
        for name in frame.keys() {
            // The topic has its own capture rules.
            if name != "_" && self.enclosing_scope_may_declare(name) {
                let sym = crate::symbol::Symbol::intern(name);
                self.code.block_shadow_ranges.push((sym, start, end));
            }
        }
    }

    pub(super) fn note_forced_outer_scalar_capture(&mut self, name: &str, writes: bool) {
        let sym = crate::symbol::Symbol::intern(name);
        if !self.code.forced_free_var_syms.contains(&sym) {
            self.code.forced_free_var_syms.push(sym);
        }
        if writes && !self.code.forced_free_var_writes.contains(&sym) {
            self.code.forced_free_var_writes.push(sym);
        }
    }

    /// Emit the declaration-time type-constraint registration op for a
    /// `my TYPE $x`-family declaration. A `my`/`state` declaration lexically
    /// inside a routine, or directly inside a plain `{ ... }` block (see
    /// `lexically_in_block`), gets `SetVarTypeScoped` — env-only
    /// registration, exactly like a typed parameter — so its constraint dies
    /// with the frame/block instead of leaking onto a same-named variable
    /// elsewhere through the global name-keyed store
    /// (`news/2026-09/type-constraint-global-side-table-retired.md`).
    ///
    /// ADR-0042 slice 1: `@`/`%` containers now use the same scoped opcode as
    /// scalars. Their element/key metadata is embedded directly on the
    /// container VALUE (`ArrayData`/`HashData`) by the mutation chokepoints
    /// (`element_constraint_for` / `container_type_metadata`), not read
    /// through the global map at the hot push/subscript paths any more — the
    /// global-map registration this doc comment used to require for those
    /// paths is no longer their source of truth, so containers no longer need
    /// to be excluded from scoping. `&` (routines are not scoped this way)
    /// stays excluded. Everything else keeps the both-store `SetVarType`:
    /// `our` (package-scoped, outlives the frame), dynamics (`$*x`, read
    /// cross-frame by design), a bare `$` (name `__ANON_STATE#`, stored by
    /// name), and mainline declarations outside
    /// any block (no frame/scope to scope to).
    fn emit_set_var_type(&mut self, name: &str, name_idx: u32, tc_idx: u32, is_our: bool) {
        self.emit_set_var_type_op(name, name_idx, tc_idx, is_our, false);
    }

    /// [`Self::emit_set_var_type`] for the block-entry pre-registration
    /// (`hoist_typed_var_decls`): same store selection, value-neutral execution
    /// (see `OpCode::SetVarTypeHoisted`).
    pub(super) fn emit_hoisted_set_var_type(
        &mut self,
        name: &str,
        name_idx: u32,
        tc_idx: u32,
        is_our: bool,
    ) {
        self.emit_set_var_type_op(name, name_idx, tc_idx, is_our, true);
    }

    /// Record that this chunk declares `name` with no type constraint, for
    /// the slot kinds `emit_set_var_type_op` would bake a constraint onto
    /// (ADR-13757).
    pub(super) fn note_untyped_local_declaration(&mut self, name: &str) {
        if Self::is_simple_scalar_store_name(name) {
            self.code.note_untyped_declaration(name);
        } else if let Some(bare) = name.strip_prefix(['@', '%'])
            && Self::is_plain_lexical_name(bare)
        {
            // An `@`/`%` declared without a constraint: only the plain
            // lexical names are slot-addressed stores (the same names
            // `note_declared_local` records).
            self.code.note_untyped_declaration(name);
        }
    }

    /// Record that this chunk declares `name`'s variable itself, so its type
    /// record is looked up in the running frame only
    /// (`BindingDesc::declared_here`, ADR-13757 step 4). For the `@`/`%`
    /// names; a plain scalar's declaration is recorded with its constraint.
    pub(super) fn note_declared_local(&mut self, name: &str) {
        if let Some(bare) = name.strip_prefix(['@', '%'])
            && Self::is_plain_lexical_name(bare)
        {
            self.code.note_declared_local(name);
        }
    }

    /// Record a parameter's declaration (ADR-13757). An untyped, non-aliasing
    /// parameter is unconstrained except for `is copy` scalars, whose fresh
    /// containers have an `Any` constraint. The binder writes constrained
    /// parameters' records into the callee frame. A sigilless, `is rw` or
    /// `is raw` parameter uses the caller's container and its constraint.
    pub(super) fn note_param_declaration(&mut self, pd: &crate::ast::ParamDef) {
        let name = pd.storage_name();
        if (pd.type_constraint.is_some() || pd.type_capture.is_some())
            && pd.traits.iter().any(|t| t == "copy" || t == "rw")
        {
            let ty = pd.type_constraint.clone().unwrap_or_default();
            let slot = self.local_map.get(name.as_ref() as &str).copied();
            self.rebindable_typed_params
                .insert(name.to_string(), (ty, slot));
        }
        if pd.sigilless || pd.traits.iter().any(|t| t == "rw" || t == "raw") {
            // The caller's container constrains a store through it, and the
            // binder carries that constraint into this frame. The slot is still
            // this routine's own variable, so a store asks only this frame for
            // the record, never the frames that called it: a caller's
            // same-named `Pair $v` must not constrain this `$v is rw`.
            if Self::is_simple_scalar_store_name(&name) {
                self.code.note_declared_local(&name);
            }
            return;
        }
        if pd.assignment_type_constraint().is_none() && pd.type_capture.is_none() {
            if Self::is_simple_scalar_store_name(&name) {
                self.code.note_untyped_declaration(&name);
            } else {
                // An untyped `@`/`%` PARAMETER is not an untyped slot: the
                // binder carries a typed argument's constraint into this frame
                // by name (`sub f(%p)` called with a `my Int %h`), which a store
                // must still check. Only a `my` declaration is untyped.
                self.note_declared_local(&name);
            }
        } else if Self::is_simple_scalar_store_name(&name) {
            if pd.type_constraint.is_none()
                && pd.type_capture.is_none()
                && let Some(tc) = pd.assignment_type_constraint()
            {
                // `$x is copy`: its fresh container is `of Any`, which the
                // binder records in the callee frame. Bake it like
                // `my Any $x`, so a store need not find the record by name.
                let tc_idx = self.code.add_constant(Value::str(tc.to_string()));
                self.code.note_declared_constraint(&name, tc);
                self.code
                    .note_declared_constraint_text(&name, tc_idx, true, false);
            } else {
                self.code.note_declared_local(&name);
                let below_any = pd
                    .type_constraint
                    .as_deref()
                    .is_some_and(|tc| !matches!(tc.split(':').next(), Some("Any" | "Mu" | "Cool")));
                if below_any
                    && !pd.traits.iter().any(|t| t == "copy")
                    && let Some(&slot) = self.local_map.get(name.as_ref() as &str)
                    && let Some(desc) = self.code.binding_descs.get_mut(slot as usize)
                {
                    desc.flags.note_typed_readonly_param();
                }
            }
        } else {
            self.note_declared_local(&name);
        }
    }

    fn emit_set_var_type_op(
        &mut self,
        name: &str,
        name_idx: u32,
        tc_idx: u32,
        is_our: bool,
        hoisted: bool,
    ) {
        // A constraint naming a `constant` type alias is its target, settled
        // here as rakudo settles it at compile time: resolved at run time by
        // name, a caller's same-named sigilless `my \T` answered (#13728).
        let tc_idx = self.type_alias_resolved_constant(name, tc_idx);
        // The short name of a scalar `our` ends with its block like a `my`, and
        // its record must not replace an enclosing same-named variable's; the
        // package variable's own cell carries the type (#23620).
        let scoped = (!is_our || Self::is_simple_scalar_store_name(name))
            && (self.is_routine || self.lexically_in_routine || self.lexically_in_block)
            && !name.starts_with('&')
            && !name.starts_with('*')
            && name != "__ANON_STATE#"
            && !name.contains("::");
        // Bake the declaration-settled constraint onto the slot, so a store does
        // not re-derive from the env what the source said here (#8877). Only
        // the plain-scalar slots the store fast path serves: for `@a`/`%h` the
        // env holds `parse_container_constraint`'s *value* type, which for
        // `my Int %h{Str}` is not the declaration text, and `&f`/`$*x`/`our`
        // are not slot-addressed stores at all.
        if !is_our {
            self.note_declared_local(name);
        }
        // The facts are kept per name, so an `our Str $x` still has a say: it
        // keeps a same-named `my Int $x` of the chunk from settling its slot.
        if Self::is_simple_scalar_store_name(name) {
            let tc = self
                .code
                .constants
                .get(tc_idx as usize)
                .and_then(|c| c.as_str().map(str::to_owned));
            if let Some(tc) = tc {
                self.code.note_declared_constraint(name, &tc);
                let plain = !is_our
                    && crate::known_types::is_known_type_constraint(&tc)
                    && !tc
                        .bytes()
                        .any(|b| matches!(b, b':' | b'(' | b'[' | b'{' | b' '));
                self.code
                    .note_declared_constraint_text(name, tc_idx, plain, hoisted);
            }
        }
        let tc_idx = self.written_type_constant(tc_idx);
        if hoisted {
            self.code.emit(OpCode::SetVarTypeHoisted {
                name_idx,
                tc_idx,
                scoped,
            });
        } else if scoped {
            self.code
                .emit(OpCode::SetVarTypeScoped { name_idx, tc_idx });
        } else {
            self.code.emit(OpCode::SetVarType { name_idx, tc_idx });
        }
    }

    /// For a genuine assignment (`$*x = ...`) to a dynamic variable, emit a
    /// runtime guard that throws X::Dynamic::NotFound when the dynamic var is
    /// not in scope (Raku requires `my $*x` first). A parameter or a `my`
    /// declaration introduces the variable, so they do not ask. No-op for any
    /// non-dynamic name (the sigil-stripped form must begin with the `*` twigil).
    // Cost: O(|name|).
    pub(super) fn maybe_emit_dynamic_var_check(&mut self, name: &str) {
        let bare = name.trim_start_matches(['$', '@', '%', '&']);
        if let Some(rest) = bare.strip_prefix('*')
            && !rest.is_empty()
            && !self.local_map.contains_key(name)
        {
            // Use the same (possibly package-qualified) key the store uses so the
            // runtime env lookup in CheckDynamicVarDeclared matches the declared
            // var's env entry exactly.
            let key = self.qualify_variable_name(name);
            let idx = self.code.add_constant(Value::str(key));
            self.code.emit(OpCode::CheckDynamicVarDeclared(idx));
        }
    }

    /// [`Self::maybe_emit_dynamic_var_check`] for the variable that a step or an
    /// element store writes: `$*x`, or the root of `@*x[0]` and `%*h<a><b>`.
    // Cost: O(d), d = depth of the subscript chain.
    pub(super) fn check_dynamic_target(&mut self, target: &Expr) {
        let mut root = target.peel_parens();
        while let Expr::Index { target, .. } | Expr::MultiDimIndex { target, .. } = root {
            root = target.peel_parens();
        }
        match root {
            Expr::Var(name) if name.starts_with('*') => self.maybe_emit_dynamic_var_check(name),
            Expr::ArrayVar(name) if name.starts_with('*') => {
                self.maybe_emit_dynamic_var_check(&format!("@{name}"));
            }
            Expr::HashVar(name) if name.starts_with('*') => {
                self.maybe_emit_dynamic_var_check(&format!("%{name}"));
            }
            _ => {}
        }
    }

    /// Push the current value of a named scalar variable, mirroring the slot
    /// resolution of `emit_set_named_var` (local slot if present, else global).
    fn emit_get_named_var(&mut self, name: &str) {
        if let Some(&slot) = self.local_map.get(name) {
            self.code.emit(OpCode::GetLocal(slot));
        } else {
            self.emit_variable_read_by_name(name);
        }
    }

    /// Compile arguments for a `**@`-slurpy output routine (`say`/`put`/`print`/
    /// `note`). Such a routine keeps each argument whole: a `.Slip`/`slip(...)`
    /// VALUE prints as a list (`say @a.Slip` → `(1 2 3)`), it does NOT flatten
    /// into separate arguments. Only an explicit `|EXPR` pipe flattens at the
    /// call site (`say |@a` → `123`). So every non-pipe argument gets a `DeSlip`
    /// that demotes a top-level Slip value to a Seq, dodging the op's
    /// Slip-flatten pass; `|EXPR` args (already a `MakeSlip`) are left to flatten.
    fn compile_slurpy_out_args(&mut self, exprs: &[Expr]) {
        self.expect_late_writes_in(exprs);
        let mut rendering_runs_code = false;
        for expr in exprs {
            // These statement-form listops have the same `**@` / `**%`
            // split as their routine forms.  Preserve the in-band named
            // marker for a colonpair (or bareword fat-arrow) written directly
            // in their argument list, so the I/O op can leave it out of the
            // positional output.  A grouped Pair is deliberately not this
            // shape and remains printable data (ADR-0021).
            if matches!(expr, Expr::Binary { op, .. } if *op == TokenKind::FatArrow) {
                self.mint_named_pair = true;
            }
            self.note_slip_argument(expr);
            self.compile_expr(expr);
            if rendering_runs_code {
                self.keep_operand_cell(expr);
            }
            rendering_runs_code |= Self::rendering_can_run_code(expr);
            if !Self::is_slip_interpolation_arg(expr) {
                self.code.emit(OpCode::DeSlip);
            }
        }
        let operands: Vec<&Expr> = exprs.iter().collect();
        self.reread_late_written_operands(&operands, |c, expr, _| {
            c.compile_expr(expr);
            c.code.emit(OpCode::DeSlip);
        });
    }

    /// Whether `expr` is a `|EXPR` argument-list interpolation marker.
    ///
    /// ADR-0054: this is the ONLY thing that makes an argument spread into
    /// the caller's argument list. A `Slip` VALUE an ordinary argument
    /// merely evaluates to (`f(@a.Slip)`) is one argument, not a spread
    /// request — the compiler is the only place that can tell the two
    /// apart, since by the time the VM sees the value the `|` is gone.
    pub(super) fn is_slip_interpolation_arg(expr: &Expr) -> bool {
        matches!(
            expr,
            Expr::Unary {
                op: TokenKind::Pipe,
                ..
            }
        )
    }

    /// The argument source `name` (`var` or `key=var`) with its variable
    /// spelled as [`Self::slot_spelling`] spells it.
    // Cost: O(1) -- one `local_map` probe.
    fn hidden_slot_source_name(&self, name: String) -> String {
        let (key, var) = match name.split_once('=') {
            Some((k, v)) => (Some(k), v),
            None => (None, name.as_str()),
        };
        let spelled = self.slot_spelling(var);
        if spelled == var {
            return name;
        }
        match key {
            Some(k) => format!("{k}={spelled}"),
            None => spelled.into_owned(),
        }
    }

    /// The name by-name readers find the variable `name` under. A `for` loop
    /// binds its parameters to fresh hidden slots (`__mutsu_for_param_N`,
    /// `__mutsu_for_mparam_N`), while a `WrapVarRef` tag or an argument
    /// source named the declared spelling. A reader that resolved that
    /// spelling by name found another slot of the chunk -- a later loop's
    /// `$name`, or a later `my $name` -- and bound its unset value:
    /// `for %h.kv -> $name, $v { C.new(:value($name)) }` built `C` with
    /// `Any` (Alma).
    ///
    /// `$OUR::x` is the package variable it stands for here (`$GLOBAL::x`,
    /// `$P::x`): a routine that stores through the tag runs in a package of
    /// its own (#24833).
    // Cost: O(1) -- one `local_map` probe; O(n) for an `OUR::` name of length n.
    pub(super) fn slot_spelling<'n>(&self, name: &'n str) -> std::borrow::Cow<'n, str> {
        let sigil = usize::from(name.starts_with(['@', '%']));
        if let Some(rest) = name[sigil..].strip_prefix("OUR::")
            && !rest.is_empty()
        {
            let package = self.runtime_current_package();
            // `$OUR::P::x` of a file is `$P::x`.
            let package = match package == "GLOBAL" && rest.contains("::") {
                true => String::new(),
                false => format!("{package}::"),
            };
            return std::borrow::Cow::Owned(format!("{}{package}{rest}", &name[..sigil]));
        }
        if let Some(&slot) = self.local_map.get(name)
            && let Some(hidden) = self.code.locals.get(slot as usize)
            && hidden != name
            && crate::binding_desc::is_hidden_for_param(hidden)
        {
            return std::borrow::Cow::Owned(hidden.clone());
        }
        std::borrow::Cow::Borrowed(name)
    }

    /// Whether the bareword `name` of an EVAL unit is a sigilless term of the
    /// code around the `EVAL`, which this unit has no slot for.
    // Cost: O(1).
    fn reads_eval_callers_term(&self, name: &str) -> bool {
        self.in_eval_unit
            && self.eval_outer_term_names.contains(name)
            && !self.class_names_current_scope.contains(name)
            && !self.lexical_types_in_scope.contains(name)
    }

    fn positional_arg_source_name(&self, expr: &Expr) -> Option<String> {
        let expr = Self::peel_variable_parens(Self::peel_assign_parens(expr));
        match expr {
            // A sigilless binding is stored under its term key (ADR-12441).
            Expr::BareWord(name) if self.names_sigilless_binding(name) => {
                Some(crate::term_names::term_key(name))
            }
            // An EVAL unit has no slot map for its caller. Its by-name
            // bareword read can still resolve a caller's sigilless term, so
            // the argument source must name the same term-namespace binding.
            Expr::BareWord(name) if self.reads_eval_callers_term(name) => {
                Some(crate::term_names::term_key(name))
            }
            // A core type name is a type reference, not a variable: `A(Any)` /
            // `A(Int)` is a coercion literal, which the call checks by the
            // argument having no variable source.
            Expr::BareWord(name) if crate::known_types::is_known_type_constraint(name) => None,
            // A `::T` type capture (this routine's, or an enclosing one's read
            // from a closure) is a type too. Recorded as a source, a sigilless
            // callee parameter (`sub f(\type)`) aliased the caller's `T` and
            // the return wrote the callee's view of it back, so after
            // `f(T)` the caller's `T` was the `Package` type object (Red's
            // `add-column`).
            Expr::BareWord(name)
                if self.reads_own_type_capture(name)
                    || self.in_closure_body_for_type_capture(name) =>
            {
                None
            }
            // Nor is a declared routine a variable.
            Expr::CodeVar(name) if self.code_name_is_routine(&format!("&{name}")) => None,
            // A constant is its value.
            Expr::BareWord(name) if self.names_term_constant(name) => None,
            // A type of the program, an enum value, a call without arguments:
            // a value no `is rw` parameter takes.
            Expr::BareWord(name) if !self.bareword_denotes_variable(name) => None,
            Expr::BareWord(name) => Some(name.to_string()),
            // DoStmt wrapping a VarDecl: `my $c = 42` passed as argument
            Expr::DoStmt(_) | Expr::AssignExpr { .. } | Expr::CompoundAssign { .. }
                if self.leaves_native_value(expr) =>
            {
                None
            }
            Expr::DoStmt(stmt) => stmt.declared_var_key(),
            // For FatArrow (named args like `:into(%h)`), encode "key=varname"
            // so the VM can write back to the variable after a builtin call.
            Expr::Binary {
                left,
                op: crate::token_kind::TokenKind::FatArrow,
                right,
                ..
            } => {
                let key = match left.as_ref() {
                    Expr::Literal(lit) => lit.as_str(),
                    Expr::BareWord(s) => Some(s.as_str()),
                    _ => None,
                };
                // A sigilless alias value (`:p(alias)`) is stored under its
                // term key, as a positional one is (#16230).
                let val_name = match Self::ungrouped_variable(right) {
                    Expr::BareWord(n) if self.names_sigilless_binding(n) => {
                        Some(crate::term_names::term_key(n))
                    }
                    right => Self::extract_inner_varname(right),
                };
                if let (Some(k), Some(v)) = (key, val_name) {
                    Some(format!("{}={}", k, v))
                } else {
                    None
                }
            }
            // An assignment evaluates to its target's container (`f($x -= 2)`
            // binds an `is rw` parameter to `$x`), so it names that target
            // like the plain variable would; a method call's arguments carry
            // no `WrapVarRef` tag to say so otherwise (#13934).
            Expr::AssignExpr { is_bind: false, .. } | Expr::CompoundAssign { .. } => {
                self.lvalue_root_key(expr, crate::ast::LvaluePeel::ASSIGN)
            }
            other => {
                let name = other.peel_parens().var_key()?;
                // `$LEXICAL::x` and `$MY::x` are the `$x` they name.
                Some(match self.my_pad_store_name(&name) {
                    Some(plain) => plain.to_string(),
                    None => name,
                })
            }
        }
    }

    /// Extract variable name from an expression, including through DoStmt/SyntheticBlock.
    // Cost: O(s + |name|), s = statements of a declaration's SyntheticBlock.
    fn extract_inner_varname(expr: &Expr) -> Option<String> {
        match expr {
            Expr::DoStmt(stmt) => stmt.declared_var_key(),
            other => other.var_key(),
        }
    }

    /// Bitmask of the argument positions written as a literal, or as an
    /// anonymous native scalar declaration, of a type that has a native
    /// counterpart (`Int`, `Num`, `Str`), for
    /// `OpCode::CallFunc`'s `literal_native_args`. A literal carries no source
    /// variable, so multi dispatch had no `var_type` to rank a native candidate
    /// with and `multi d(int)` / `multi d(Int)` called as `d(5)` answered `Int`
    /// where rakudo answers `int`.
    ///
    /// The test is on the SHAPE, not on the runtime value: rakudo agrees that
    /// `d("7".Int)` -- an in-range boxed `Int` produced at runtime -- picks
    /// `Int`. Positions past 15 are never marked (a call with 16+ positional
    /// arguments and a native `multi` candidate is not worth a wider carrier);
    /// leaving a bit clear only preserves the old ranking for that position.
    ///
    /// `floor`/`ceiling`/`ceil` (#9012) read this SAME field for a different
    /// question -- not "which candidate should multi dispatch rank first" but
    /// "does the free-function form's return type stay `Num` or become
    /// `Int`" -- and the two questions disagree on a bare literal. Rakudo
    /// ranks `d(5)` as if `5` were `int` (that is what the general mask
    /// above encodes), but `ceiling(3.2e0)` still returns a boxed `Int`: a
    /// literal is never a native CONTAINER, only a value shaped like one.
    /// Route exactly these three (single-argument) names through
    /// [`Self::is_declared_native_arg`] instead, which is the strict
    /// "genuinely declared native" subset of [`Self::is_native_literal_arg`]
    /// -- a declared-native local or an inline `my num $ = ...` argument,
    /// never a bare literal or a folded constant.
    fn literal_native_args_mask(&self, name: &Symbol, args: &[Expr]) -> u32 {
        if args.len() == 1 && name.with_str(|n| matches!(n, "floor" | "ceiling" | "ceil")) {
            return u32::from(self.is_declared_native_arg(&args[0]));
        }
        // Low half: positions that are genuinely native; high half: positions
        // written as a (possibly folded) literal, which rakudo dispatches as a
        // boxed value (#13065) but a `proto` gate still wants to see.
        let mut mask = 0u32;
        for (i, arg) in args
            .iter()
            .enumerate()
            .take(crate::opcode::LITERAL_MASK_SHIFT as usize)
        {
            if let Some(native) = self.native_arg_type(arg) {
                // No `int` parameter takes a `uint`, so the mask tells them
                // apart. Arithmetic on a `uint` and `$u++` answer a boxed value.
                if crate::native_types::native_family(native) != Some("uint") {
                    mask |= 1 << i;
                } else if self.is_declared_native_arg(arg)
                    && !matches!(Self::peel_assign_parens(arg), Expr::PostfixOp { .. })
                {
                    mask |= crate::opcode::unsigned_native_bits(i);
                }
            } else if self.is_native_literal_arg(arg) {
                mask |= 1 << (i as u32 + crate::opcode::LITERAL_MASK_SHIFT);
            }
        }
        mask
    }

    /// Whether `arg`'s call-site SHAPE is a genuinely declared native scalar:
    /// either a plain read of a local declared with a native type constraint
    /// (`my num $y = ...; f($y)`), or an inline anonymous native declaration
    /// used directly as the argument (`f(my num $ = ...)`, which parses to a
    /// `DoStmt` wrapping the `VarDecl` -- `my uint32 $ = 1` has no named
    /// lexical metadata for the runtime matcher to inspect, but its call-site
    /// shape still identifies it as a native argument). Unlike
    /// [`Self::is_native_literal_arg`], a bare literal or a const-folded
    /// expression does NOT count here: those are boxed values shaped like a
    /// native one, not native containers, and `floor`/`ceiling`/`ceil`'s
    /// `literal_native_args_mask` special case (#9012) needs exactly that
    /// distinction.
    ///
    /// An assignment or a step is its variable, and so is a declaration:
    /// `f($x = 5)`, `f($x += 1)`, `f($x++)`, `f(my int $x = 5)`.
    // Cost: O(d), d = dimensions of a subscript.
    fn is_declared_native_arg(&self, arg: &Expr) -> bool {
        self.declared_native_arg_type(arg).is_some()
    }

    /// The native type [`Self::is_declared_native_arg`] finds.
    // Cost: O(d), d = dimensions of a subscript.
    fn declared_native_arg_type<'a>(&'a self, arg: &'a Expr) -> Option<&'a str> {
        let native = |name: &str, type_constraint: &str| {
            !name.starts_with(['@', '%', '&'])
                && crate::native_types::is_native_array_element_type(type_constraint)
        };
        let variable = match Self::peel_assign_parens(arg) {
            Expr::DoStmt(stmt) => {
                return match stmt.as_ref() {
                    Stmt::VarDecl {
                        name,
                        type_constraint: Some(type_constraint),
                        ..
                    } if native(name, type_constraint) => Some(type_constraint),
                    _ => None,
                };
            }
            Expr::BareWord(name) => return self.native_term_type(name),
            Expr::Var(name) | Expr::AssignExpr { name, .. } => name,
            Expr::CompoundAssign { target, .. }
            | Expr::PostfixOp {
                op: TokenKind::PlusPlus | TokenKind::MinusMinus,
                expr: target,
            }
            | Expr::Unary {
                op: TokenKind::PlusPlus | TokenKind::MinusMinus,
                expr: target,
                ..
            } => match target.as_ref() {
                Expr::Var(name) => name,
                _ => return None,
            },
            // `f(@a[0])` over `my int @a`: the element, read as a native value.
            element @ (Expr::Index { .. } | Expr::MultiDimIndex { .. }) => {
                return self.native_element_arg_type(element);
            }
            _ => return None,
        };
        self.declared_or_viewed_type(variable)
            .filter(|type_constraint| native(variable, type_constraint))
            .map(String::as_str)
    }

    /// The native type of the argument `arg` when it is a native value.
    // Cost: O(n), n = operands of the expression.
    pub(super) fn native_arg_type<'a>(&'a self, arg: &'a Expr) -> Option<&'a str> {
        self.declared_native_arg_type(arg)
            .or_else(|| self.native_arithmetic_arg_type(arg))
    }

    /// One position's test for `literal_native_args_mask`. An anonymous native
    /// scalar declaration is included as well: `my uint32 $ = 1` has no named
    /// lexical metadata for the runtime matcher to inspect, but its call-site
    /// shape still identifies it as a native argument.
    ///
    /// A NEGATED numeric
    /// literal counts: `-3` parses as `Unary { Minus, Literal(3) }` rather than
    /// a negative literal, and rakudo ranks `d(-3)` on `int` exactly as it ranks
    /// `d(3)`.
    ///
    /// An expression that CONSTANT-FOLDS to such a literal counts too, because
    /// rakudo folds during optimization and the call site is indistinguishable
    /// from the literal one by the time dispatch runs: `d(5 + 0)` ranks on
    /// `int` exactly as `d(5)` does. Reusing `const_operand` (ADR-0006 §2.1)
    /// rather than a private walker keeps the operator-override safety with it
    /// -- a unit that declares `infix:<+>` folds nothing, so its call sites
    /// fall back to the literal-only reading. A fold that leaves the native
    /// width lands on `BigInt`, which is not accepted here, so
    /// `d(2**35 * 2**35)` still ranks as boxed.
    fn is_native_literal_arg(&self, arg: &Expr) -> bool {
        let is_native_scalar = |v: &Value| {
            matches!(
                v.view(),
                crate::value::ValueView::Int(_)
                    | crate::value::ValueView::Num(_)
                    | crate::value::ValueView::Str(_)
            )
        };
        if self.is_declared_native_arg(arg) || self.is_native_arithmetic_arg(arg) {
            return true;
        }
        // The literal shapes are recognised without folding, so they still
        // rank native in a unit that declares an operator (which turns folding
        // off entirely).
        match arg {
            Expr::Literal(v) if is_native_scalar(&(v.to_value())) => return true,
            Expr::Unary {
                op: TokenKind::Minus,
                expr,
                ..
            } if matches!(
                expr.as_ref(),
                Expr::Literal(v) if matches!(
                    v.view(),
                    crate::ast::LitView::Int(_) | crate::ast::LitView::Num(_)
                )
            ) =>
            {
                return true;
            }
            _ => {}
        }
        // `const_operand` does not itself check whether folding is allowed --
        // its `try_const_fold_*` callers do -- so gate on that here, and record
        // the reliance so a user operator declared later in the unit still
        // triggers the refold pass.
        if !self.const_fold_enabled() {
            return false;
        }
        let folded = self
            .const_operand(arg)
            .is_some_and(|v| is_native_scalar(&v));
        if folded {
            self.fold_ctx.note_folded();
        }
        folded
    }

    /// The chunk's `$_` is an element of a source whose items are in no
    /// container (`(1, 2).map({ ... })`).
    // Cost: O(1).
    pub fn seed_bare_topic(&mut self) {
        self.bare_for_topic = Some(self.local_map.get("_").copied());
    }

    /// The rest of the topic's scope binds `$_` to something else (`$_ := $x`),
    /// which may be a container.
    // Cost: O(1).
    pub(super) fn note_topic_rebind(&mut self) {
        self.readonly_env_topic = false;
        self.readonly_topic_slot = None;
        self.bare_for_topic = None;
    }

    /// Whether `$_` is the topic of a `given` or `for` over values that are in
    /// no container.
    // Cost: O(1).
    pub(super) fn is_bare_topic(&self) -> bool {
        match self.local_map.get("_") {
            Some(slot) => {
                self.readonly_topic_slot == Some(*slot) || self.bare_for_topic == Some(Some(*slot))
            }
            None => self.readonly_env_topic || self.bare_for_topic == Some(None),
        }
    }

    /// Whether `name` is a readonly `$` parameter of the routine being compiled,
    /// or of an enclosing one that this body captures without rebinding it, or
    /// a scalar bound to a value or to a readonly alias
    /// ([`Self::scope_readonly_scalar`]).
    // Cost: O(d), d = the depth of the lexical scope chain.
    pub(super) fn is_readonly_scalar_param(&self, name: &str) -> bool {
        self.readonly_scalar_params.contains(name)
            || (name == "_"
                && (self
                    .readonly_topic_slot
                    .is_some_and(|slot| self.local_map.get("_") == Some(&slot))
                    || (self.readonly_env_topic && !self.local_map.contains_key("_"))))
            || (self.enclosing_readonly_scalar_params.contains(name)
                && !self.local_map.contains_key(name))
            || self.scope_readonly_scalar(name)
    }

    /// Whether `expr` reads a readonly `$` parameter of the routine being
    /// compiled ([`Self::readonly_scalar_params`]), directly or as the value
    /// of a `key => $p` named argument. Such an operand is a value, not a
    /// container: it gets no container tag and no rw-writeback source, so an
    /// `is rw` parameter refuses it (#13782).
    // Cost: O(1).
    pub(super) fn is_readonly_param_operand(&self, expr: &Expr) -> bool {
        match expr {
            Expr::Var(name) => self.is_readonly_scalar_param(name),
            Expr::CodeVar(name) => self.is_readonly_scalar_param(&format!("&{name}")),
            Expr::Binary {
                op: crate::token_kind::TokenKind::FatArrow,
                right,
                ..
            } => {
                matches!(right.as_ref(), Expr::Var(name) if self.is_readonly_scalar_param(name))
            }
            _ => false,
        }
    }

    /// The source descriptor of the variable a `|%h` or `|$h` argument slips.
    // Cost: O(1).
    fn slip_source_variable(&mut self, arg: &Expr) -> Option<Value> {
        let Expr::Unary { expr, .. } = arg else {
            return None;
        };
        let name = match expr.as_ref() {
            Expr::HashVar(name) => format!("%{name}"),
            Expr::Var(name) => name.clone(),
            _ => return None,
        };
        let plain = name.strip_prefix('%').unwrap_or(&name);
        if !plain.starts_with(|c: char| c.is_alphabetic() || c == '_') {
            return None;
        }
        let name = self.hidden_slot_source_name(name);
        Some(match self.local_map.get(&name) {
            Some(&slot) => Value::pair(name, Value::int(i64::from(slot))),
            None => Value::str(name),
        })
    }

    /// Whether a declaration of `name` in the current scope hides a local of an
    /// enclosing one.
    // Cost: O(d), d = open scopes.
    fn shadows_outer_local(&self, name: &str) -> bool {
        self.enclosing_local_names.contains(name)
            || self
                .local_scopes
                .split_last()
                .is_some_and(|(_, outer)| outer.iter().any(|scope| scope.contains_key(name)))
    }

    /// [`Self::add_arg_sources_constant`] for a method or `&name` call, which also tells
    /// which arguments are native values (#23866).
    // Cost: O(n), n = AST nodes of the arguments.
    fn add_typed_arg_sources_constant(&mut self, args: &[Expr]) -> Option<u32> {
        self.add_arg_sources(args, native_args::NativeNotes::Values)
    }

    fn add_arg_sources_constant(&mut self, args: &[Expr]) -> Option<u32> {
        self.add_arg_sources(args, native_args::NativeNotes::None)
    }

    fn add_arg_sources(&mut self, args: &[Expr], notes: native_args::NativeNotes) -> Option<u32> {
        let native_values = notes != native_args::NativeNotes::None;
        let native_literal = (notes == native_args::NativeNotes::ValuesAndLiteral)
            .then(|| self.literal_beside_native(args))
            .flatten();
        let mut entries = Vec::with_capacity(args.len());
        // `f(:$x, y => 1)`: the call as a whole passes no bare named arguments
        // (`BareArgs::named`), so each one that is bare says so itself.
        let some_named_container = args.iter().any(|arg| {
            matches!(
                arg,
                Expr::Binary {
                    op: TokenKind::FatArrow,
                    ..
                }
            ) && !self.is_bare_named_arg(arg)
        });
        for (position, arg) in args.iter().enumerate() {
            if Self::is_slip_interpolation_arg(arg) {
                // ADR-0054 S1/S2 (third entry shape): a `|EXPR` position
                // spreads into zero or more runtime arguments, so it carries
                // no single traceable rw source -- mark it with a sentinel
                // distinct from "no source" (`NIL`), `Str(name)` and
                // `Pair(name, Int(slot))`. `decode_arg_sources` returns these
                // positions so a call op can spread by call-site syntax
                // instead of the argument's runtime Slip-shape.
                // `|%h` and `|$h` also name their variable, `[TRUE, source]`:
                // the elements of a hash are the named arguments' containers.
                entries.push(match self.slip_source_variable(arg) {
                    Some(source) => Value::array(vec![Value::TRUE, source]),
                    None => Value::TRUE,
                });
                continue;
            }
            if let Expr::DoStmt(stmt) = arg
                && let Stmt::VarDecl {
                    name,
                    is_our: false,
                    ..
                } = stmt.as_ref()
                && self.shadows_outer_local(name)
            {
                self.declare_local(name);
            }
            let bare_named = matches!(arg, Expr::Binary { op: TokenKind::FatArrow, right, .. }
                if self.reads_bare_binding(right));
            let source = if !bare_named
                && !self.is_readonly_param_operand(arg)
                && let Some(name) = self.positional_arg_source_name(arg)
            {
                let name = self.hidden_slot_source_name(name);
                // §1.4/§1.5: bake the caller's local slot for a plain source var
                // as `Pair(name, Int(slot))`, so the rw-arg writeback can target
                // the LIVE (inner shadow) slot instead of the by-name `position`
                // (outer) slot. A source with no local slot, or an encoded
                // `key=var` named form, stays a bare `Str(name)`. Decoders extract
                // the name from either shape, so existing consumers are unchanged.
                match self.local_map.get(&name) {
                    Some(&slot) if !name.contains('=') => {
                        Value::pair(name, Value::int(slot as i64))
                    }
                    _ => Value::str(name),
                }
            } else if some_named_container && self.is_bare_named_arg(arg) {
                Value::str_from(crate::opcode::BARE_NAMED_SOURCE)
            } else {
                Value::NIL
            };
            let is_named =
                Self::is_named_arg_expr(arg) && Self::callsite_line_marker_const(arg).is_none();
            // `[TYPE, source]` is an argument known to be a native value.
            let native = match native_literal {
                Some((at, native)) if at == position => Some(native),
                _ => self.native_arg_type(arg),
            };
            let source = match native {
                Some(native) if native_values && !is_named => {
                    Value::array(vec![Value::str_from(native), source])
                }
                _ => source,
            };
            // ADR-0021: the namedness of an argument belongs to the call site,
            // not to the runtime Pair flavour. Preserve that fact alongside
            // the existing source descriptor so positional-light dispatch can
            // refuse a named argument without losing rw-source tracking. A
            // bare `FALSE` means named-without-a-source; an array beginning
            // with `FALSE` carries the ordinary source descriptor in slot 1.
            // The parser's callsite-line marker (`f()`) is no argument at all:
            // every call path strips it before binding, so it does not make
            // the call a named one, which would shut the positional light
            // and TRIR doors for every parenthesized zero-argument call
            // (#18080).
            entries.push(if is_named {
                if source.is_nil() {
                    Value::FALSE
                } else {
                    Value::array(vec![Value::FALSE, source])
                }
            } else {
                source
            });
        }
        if entries.iter().all(|v| v.is_nil()) {
            None
        } else {
            Some(self.code.add_constant(Value::array(entries)))
        }
    }

    /// Whether this loop parameter is a *named* slurpy (`*%h`). It absorbs named
    /// arguments only, so it neither consumes a positional element of the
    /// iteration chunk nor makes the block's `.count` `Inf`.
    fn for_param_is_named_slurpy(name: &str, def: &crate::ast::ParamDef) -> bool {
        def.is_variadic() && name.strip_prefix('\\').unwrap_or(name).starts_with('%')
    }

    /// The number of source elements one iteration of a `for` loop consumes.
    ///
    /// Rakudo keys this on the block's `.count`: `for`/`map` batch `count`
    /// elements per call, except that a `count` of `Inf` — which any *positional*
    /// slurpy (`*@r`, `**@r`, `+@r`, `|c`) produces — or a `count` below 2 falls
    /// back to one element at a time. Optional and defaulted non-slurpy params do
    /// count (`-> $a, $b = 9` batches in twos, the short final chunk triggering
    /// the default), and a named slurpy is invisible to the positional count
    /// (`-> $a, $b, *%h` still batches in twos). So `-> $a, $b, *@rest` batches
    /// ONE element and then dies with "Too few positionals passed", exactly as
    /// rakudo does.
    fn for_chunk_arity(params: &[String], params_def: &[crate::ast::ParamDef]) -> u32 {
        let mut positionals = 0u32;
        for (i, name) in params.iter().enumerate() {
            match params_def.get(i) {
                Some(def) if Self::for_param_is_named_slurpy(name, def) => continue,
                Some(def) if def.is_variadic() => return 1,
                _ => positionals += 1,
            }
        }
        positionals.max(1)
    }

    /// Whether a `for` header's *explicit* signature declares zero positional
    /// parameters, i.e. rakudo's `.count` for that block is 0.
    ///
    /// The loop still hands such a block one element per iteration, so rakudo
    /// dies on the very first invocation -- before the body runs once -- with
    /// "Too many positionals passed; expected 0 arguments but got 1". An empty
    /// source invokes the block zero times and is therefore fine.
    ///
    /// Two spellings reach it. The parser flags `-> { ... }` directly
    /// (`explicit_zero_params`, also set for the statement-modifier spelling's
    /// `-> { ... } for LIST` and `sub () { ... } for LIST`). A signature whose
    /// only parameters are *named* slurpies (`-> *%h { ... }`) binds named
    /// arguments only and likewise never takes a positional; `for_chunk_arity`
    /// already skips those for the same reason.
    ///
    /// A block with NO signature at all (`for LIST { ... }`, `{ ... } for LIST`)
    /// is not zero-count: it binds the topic and has `.count` 1.
    fn for_zero_positional_params(
        explicit_zero_params: bool,
        param: &Option<String>,
        params: &[String],
        params_def: &[crate::ast::ParamDef],
    ) -> bool {
        if explicit_zero_params {
            return true;
        }
        if param.is_some() || params.is_empty() {
            return false;
        }
        params.iter().enumerate().all(|(i, name)| {
            params_def
                .get(i)
                .is_some_and(|def| Self::for_param_is_named_slurpy(name, def))
        })
    }

    fn build_for_bind_stmts(
        param: &Option<String>,
        param_def: &Option<crate::ast::ParamDef>,
        param_idx: Option<u32>,
        params: &[String],
        params_def: &[crate::ast::ParamDef],
        rw_block: bool,
        bare_items: bool,
    ) -> Vec<Stmt> {
        use crate::param_destructure::{bind_stmt, bound_term_decl, decl_stmt, destructure_binds};
        let mut bind_stmts = Vec::new();
        if let Some(single_param) = param
            && param_idx.is_none()
        {
            bind_stmts.push(bind_stmt(single_param.clone(), Expr::Var("_".to_string())));
        }
        // Unpack a destructuring pattern out of the value already bound to the
        // target name. Used both for the single-pattern pointy block
        // (`-> [$a, $b]`, whose target is the whole iteration value) and for each
        // pattern of a multi-parameter one (`-> [$a, $b], [$c, $d]`, whose
        // targets are the per-element synthetic params bound further below).
        if let Some(def) = param_def
            && let Some(sub_params) = &def.sub_signature
        {
            let sub_params = crate::param_destructure::rw_sub_params(sub_params, rw_block);
            // A sigilless target (`|c ($a)`) is read as the term it declares.
            let target = def.sigilless.then(|| def.storage_name().into_owned());
            destructure_binds(
                target.as_deref().or(param.as_deref()).unwrap_or("_"),
                &sub_params,
                &mut bind_stmts,
            );
        }
        // `_.elems` on the per-iteration chunk array — the number of source
        // elements that actually flowed into this batch.
        let chunk_var = || {
            Expr::Var(if params.is_empty() {
                "_".to_string()
            } else {
                "__mutsu_for_chunk".to_string()
            })
        };
        let chunk_elems = || Expr::MethodCall {
            target: Box::new(chunk_var()),
            name: Symbol::intern("elems"),
            args: Vec::new(),
            modifier: None,
            quoted: false,
            sugar: false,
        };
        // Multi-param pointy blocks (`-> $a, $b = 7`) carry a full ParamDef per
        // param. A param is *required* when it has neither an optional marker
        // (`$x?`) nor a default (`$x = expr`). When the final chunk is shorter
        // than the required count, Raku throws "Too few positionals passed"
        // mid-loop (after the full chunks have run). Emit that guard so the
        // body sees it before any bind, matching Raku's batching semantics.
        if !params_def.is_empty() {
            // A slurpy binds whatever is left over, so it is never *required* and
            // never contributes to the "expected N arguments" count -- but a
            // positional slurpy does turn the bound into a lower one ("at least
            // N"), matching rakudo's wording.
            let positional: Vec<&crate::ast::ParamDef> = params_def
                .iter()
                .enumerate()
                .filter(|(i, d)| {
                    !Self::for_param_is_named_slurpy(
                        params.get(*i).map(String::as_str).unwrap_or(""),
                        d,
                    )
                })
                .map(|(_, d)| d)
                .collect();
            let has_positional_slurpy = positional.iter().any(|d| d.is_variadic());
            let required_arity = positional
                .iter()
                .filter(|d| d.default.is_none() && !d.optional_marker && !d.is_variadic())
                .count();
            let total = positional.iter().filter(|d| !d.is_variadic()).count();
            if required_arity > 0 {
                // Rakudo words an open-ended bound as "expected at least N
                // arguments but got only M".
                let expected = if has_positional_slurpy {
                    format!(
                        "expected at least {} arguments but got only ",
                        required_arity
                    )
                } else if required_arity == total {
                    format!("expected {} arguments but got ", total)
                } else {
                    format!(
                        "expected {} or {} arguments but got ",
                        required_arity, total
                    )
                };
                let msg = Expr::Binary {
                    left: Box::new(Expr::Literal(crate::ast::Literal::str(format!(
                        "Too few positionals passed; {}",
                        expected
                    )))),
                    op: crate::token_kind::TokenKind::Tilde,
                    right: Box::new(chunk_elems()),
                    form: Default::default(),
                };
                bind_stmts.push(Stmt::If {
                    cond: Expr::Binary {
                        left: Box::new(chunk_elems()),
                        op: crate::token_kind::TokenKind::Lt,
                        right: Box::new(Expr::Literal(crate::ast::Literal::int(
                            required_arity as i64,
                        ))),
                        form: Default::default(),
                    },
                    then_branch: vec![Stmt::Die(msg)],
                    else_branch: Vec::new(),
                    binding_var: None,
                    is_statement_modifier: false,
                    is_unless: false,
                    with_kind: None,
                });
            }
        }
        // When `$_` is one of the multi-param names (e.g. `-> $_, $name`),
        // binding it first would clobber the source array before other params
        // can read from it.  Defer the `$_` binding to the end.
        let mut deferred_topic = None;
        // Which chunk element the next *positional* param binds. A named slurpy
        // (`*%h`) consumes none, so it must not shift the params after it.
        let mut positional_slot = 0usize;
        for (i, p) in params.iter().enumerate() {
            // Sigilless params are prefixed with \ by the parser, which is
            // their term-key storage name (ADR-12441).
            let actual_name = p.to_string();
            // A slurpy binds a *list*, not one chunk element: `*%h`/`+%h` gets the
            // named arguments (always none — a `for` loop passes only
            // positionals), and every other variadic (`*@r`, `**@r`, `+@r`, and
            // the sigilless capture `|c`) gets whatever is left of the chunk.
            let slurpy_kind = params_def
                .get(i)
                .filter(|d| d.is_variadic())
                .map(|d| !Self::for_param_is_named_slurpy(p, d));
            let slurpy_expr = slurpy_kind.map(|is_positional_slurpy| {
                if is_positional_slurpy {
                    // `_.skip(n).Array` — a fresh per-iteration Array holding the
                    // unconsumed tail of the chunk (empty when nothing is left).
                    // `*@r` flattens it: `_.skip(n).flat.Array`; `+@r` opens
                    // one level.
                    let call = |target: Expr, method: &str, args: Vec<Expr>| Expr::MethodCall {
                        target: Box::new(target),
                        name: Symbol::intern(method),
                        args,
                        modifier: None,
                        quoted: false,
                        sugar: false,
                    };
                    let taken = Expr::Literal(crate::ast::Literal::int(positional_slot as i64));
                    let mut rest = call(chunk_var(), "skip", vec![taken]);
                    // `for 1, 2 -> *@a { @a[0] = 7 }`: no element has a
                    // container to write.
                    if bare_items && params_def[i].slurpy && params_def[i].elems_exposed {
                        return Expr::Call {
                            name: crate::sym!("__mutsu_bare_slurpy"),
                            args: vec![rest],
                            listop: false,
                        };
                    }
                    if params_def[i].onearg {
                        let one = Expr::Literal(crate::ast::Literal::int(1));
                        rest = call(rest, "flat", vec![one]);
                    } else if params_def[i].slurpy && !params_def[i].double_slurpy {
                        rest = call(rest, "flat", Vec::new());
                    }
                    call(rest, "Array", Vec::new())
                } else {
                    Expr::Hash(Vec::new(), crate::ast::HashSpelling::Composer)
                }
            });
            let slot = positional_slot;
            if slurpy_kind.is_none() {
                positional_slot += 1;
            }
            // A param with a default value (`-> $a, $b = 7`) binds to the source
            // element when the chunk has one at this slot, else to the default.
            // Use an explicit `_.elems > slot` test (not `// default`) so a
            // present but undefined element is still bound, matching Raku.
            let element_expr = Expr::Index {
                target: Box::new(chunk_var()),
                index: Box::new(Expr::Literal(crate::ast::Literal::int(slot as i64))),
                is_positional: true,
                spelling: Default::default(),
            };
            // An optional param without a default (`-> $a, $b? {}`) seeds its
            // type object (Mu for untyped block params) when the chunk is
            // short, like an unpassed optional in a routine call.
            let missing_expr = match params_def.get(i) {
                Some(d) if d.default.is_some() => Some(d.default.clone().unwrap()),
                Some(d) if d.optional_marker => {
                    Some(crate::ast::Expr::Host(crate::ast::HostValue::new(
                        crate::value::missing_param::missing_optional_param_value(d),
                    )))
                }
                _ => None,
            };
            let has_fallback = missing_expr.is_some();
            let value_expr = match missing_expr {
                Some(fallback) => Expr::Ternary {
                    cond: Box::new(Expr::Binary {
                        left: Box::new(chunk_elems()),
                        op: crate::token_kind::TokenKind::Gt,
                        right: Box::new(Expr::Literal(crate::ast::Literal::int(slot as i64))),
                        form: Default::default(),
                    }),
                    then_expr: Box::new(element_expr),
                    else_expr: Box::new(fallback),
                },
                None => element_expr,
            };
            // A slurpy ignores the per-element/default machinery above entirely.
            let value_expr = slurpy_expr.unwrap_or(value_expr);
            // An `@`-sigil multi-param de-itemizes the chunk element: Raku binds
            // `@a` to the element's *list* (`for $@n, Any -> @a, $T` → `@a` IS the
            // 4-element array), whereas a plain assignment would wrap an itemized
            // array as a one-element array (`[$@n]`, elems=1). `DeitemizeForBind`
            // de-itemizes like `.list` but preserves the source array's element
            // type, so a typed chunk element (`array[int]`) keeps its type instead
            // of collapsing to an untyped `Array`. (A scalar param keeps plain
            // assignment + later MarkReadonly; `%`-sigil is left as plain
            // assignment — `.hash` mis-coerces an itemized hash.)
            let value_expr = if actual_name.starts_with('@') && slurpy_kind.is_none() {
                if params_def
                    .get(i)
                    .is_some_and(|def| def.traits.iter().any(|t| t == "copy"))
                {
                    // `is copy` already reifies a List-valued element into a
                    // mutable Array in the VM. Preserve that kind here;
                    // `DeitemizeForBind` deliberately calls `.list` for an
                    // untyped aggregate and would turn the copy back into an
                    // immutable List before the body sees it.
                    Expr::MethodCall {
                        target: Box::new(value_expr),
                        name: Symbol::intern("Array"),
                        args: Vec::new(),
                        modifier: None,
                        quoted: false,
                        sugar: false,
                    }
                } else {
                    Expr::DeitemizeForBind(Box::new(value_expr))
                }
            } else {
                value_expr
            };
            // An `@`/`%`-sigil multi-param loop variable is its own fresh
            // per-iteration lexical in Raku, not an alias of a same-named
            // outer `@`/`%` (unlike a plain `Stmt::Assign`, which mutates
            // whatever container the shared slot already holds in place —
            // exactly the outer container when the names collide). Declare
            // it instead, so each iteration gets a genuinely fresh container
            // and the outer variable is shadowed rather than clobbered. See
            // todo/tickets/for-multi-param-array-hash-shadow-clobbers-outer-container.md.
            // a bound declaration (the same mark `my @a := expr` uses) makes the
            // declaration a raw bind rather than a `my @a = expr`-style
            // coercing assignment, which would collapse an already
            // element-typed source array (`array[int8]`) to a plain `Array`.
            // ADR-0045 row 16: a WRITABLE scalar multi-parameter must bind the
            // chunk element RAW, for the same reason the `@`/`%` case does.
            // `for @a.kv -> $i, $v is rw` has to alias the source element, and a
            // plain `Stmt::Assign` reads the chunk slot through the ordinary
            // element chokepoint, which decontainerizes -- so the cell the
            // producer handed out arrived at `$v` as a bare value and the write
            // was lost, while the writeback that used to carry it had already
            // been retired for the iteration precisely BECAUSE the chunk carried
            // a cell. A bound declaration is the shape that does not
            // coerce, and `array_slot_ref` is idempotent, so binding
            // `_[1]` over a chunk holding a source cell aliases the SOURCE
            // element rather than the temporary chunk.
            //
            // Restricted to a plain positional with no default: a slurpy binds a
            // fresh list and a defaulted parameter may bind the default instead
            // of an element, neither of which is an alias of anything.
            let rw_scalar_alias = slurpy_kind.is_none()
                && !has_fallback
                && !actual_name.starts_with(['@', '%', '&'])
                && (rw_block
                    || params_def.get(i).is_some_and(|d| {
                        d.aliases_element() || d.traits.iter().any(|t| t == "rw")
                    }));
            let term = crate::term_names::term_spelling(&actual_name).filter(|_| rw_scalar_alias);
            let stmt = if let Some(term) = term {
                bound_term_decl(term.to_string(), value_expr)
            } else if rw_scalar_alias
                && params_def
                    .get(i)
                    .is_some_and(|d| d.traits.iter().any(|t| t == "raw"))
            {
                // `$x is raw` of an item with no container is a value, as
                // `my $x := 1` is.
                let mut decl = decl_stmt(actual_name.clone(), value_expr);
                if let Stmt::VarDecl {
                    bind,
                    has_initializer,
                    ..
                } = &mut decl
                {
                    *bind = Some(crate::ast::bind_decl::BindKind::Scalar);
                    *has_initializer = true;
                }
                crate::ast::var_marks::bound_decl_group(decl)
            } else if actual_name.starts_with(['@', '%']) || rw_scalar_alias {
                crate::ast::var_marks::bound_decl_group(decl_stmt(actual_name.clone(), value_expr))
            } else if actual_name == "_" {
                bind_stmt(actual_name.clone(), value_expr)
            } else {
                decl_stmt(actual_name.clone(), value_expr)
            };
            if actual_name == "_" {
                deferred_topic = Some(stmt);
            } else {
                bind_stmts.push(stmt);
            }
        }
        if let Some(stmt) = deferred_topic {
            bind_stmts.push(stmt);
        }
        // A multi-parameter pointy block may destructure any of its parameters
        // (`-> [$target, $variant], [$expected, $desc]`). The parameter itself is
        // bound from its chunk element above; unpack it now that it holds a value.
        for (i, def) in params_def.iter().enumerate() {
            if let Some(sub_params) = &def.sub_signature
                && let Some(name) = params.get(i)
            {
                let sub_params = crate::param_destructure::rw_sub_params(sub_params, rw_block);
                destructure_binds(name, &sub_params, &mut bind_stmts);
            }
        }
        // A type capture (`-> ::T $x`, `-> ::T`, `-> $a, ::T`) binds `T` to the
        // type object of the value its parameter received, like `my \T = $x.WHAT`.
        // A bare capture's parameter is named `__type_capture__T` by the parser.
        let capture_bind = |var: &str, cap: &str| {
            crate::ast::var_marks::bind_group(vec![Stmt::VarDecl {
                marks: crate::ast::var_marks::VarMarks {
                    bound: true,
                    term: crate::ast::var_marks::TermMark::Bound,
                    ..Default::default()
                },
                anonymous: false,
                name: cap.to_string(),
                expr: Expr::MethodCall {
                    target: Box::new(Expr::Var(var.to_string())),
                    name: Symbol::intern("WHAT"),
                    args: Vec::new(),
                    modifier: None,
                    quoted: false,
                    sugar: false,
                },
                type_constraint: None,
                is_state: false,
                is_our: false,
                is_dynamic: false,
                is_export: false,
                export_tags: Vec::new(),
                custom_traits: Vec::new(),
                has_initializer: true,
                constant: None,
                bind: None,
                where_constraint: None,
            }])
        };
        if let (Some(name), Some(def)) = (param, param_def)
            && let Some(cap) = &def.type_capture
        {
            bind_stmts.push(capture_bind(name, cap));
        }
        for (i, def) in params_def.iter().enumerate() {
            if let (Some(cap), Some(name)) = (&def.type_capture, params.get(i)) {
                bind_stmts.push(capture_bind(name, cap));
            }
        }
        // `-> (::T $a, $b)`: a part's capture, from the variable the unpacking
        // above declared.
        for (name, cap) in param_def
            .iter()
            .chain(params_def)
            .flat_map(for_param_where::part_captures)
        {
            bind_stmts.push(capture_bind(name, cap));
        }
        // Sigilless multi-params (`-> \k, \v`) are raw bindings that alias the
        // source element directly; in Raku they are writable and modifications
        // propagate back to the source (`for @a -> \k, \v { v = ... }` mutates
        // @a, `for %h.kv -> \k, \v { v = ... }` writes back through the value).
        // The caller treats any sigilless for-param as rw (see `has_sigilless`
        // in `compile_stmt`), so they must NOT be marked readonly here.
        Self::push_for_param_where_checks(param, param_def, params, params_def, &mut bind_stmts);
        bind_stmts
    }

    /// Whether every item a `for` over `iterable` yields is provably a bare
    /// value with no container of its own — see
    /// [`crate::opcode::ForLoopSpec::source_items_are_bare`]. Conservative: it
    /// answers `true` only for shapes that can never produce a container.
    // ast-walkers: allow -- follows the operand that makes the value; an unknown shape answers no
    pub fn for_iterable_yields_bare_items(iterable: &Expr) -> bool {
        match iterable {
            Expr::Grouped(inner) => Self::for_iterable_yields_bare_items(inner),
            // A single literal (`for 5 { $_ = 1 }`) aliases the literal itself.
            // A container-valued literal is excluded: its elements are the
            // items, and those are containers (`for [1,2]` parses as
            // `BracketArray`, but a folded constant could reach here).
            Expr::Literal(v) => !matches!(
                v.view(),
                crate::ast::LitView::Array { .. } | crate::ast::LitView::Hash { .. }
            ),
            // A LIST literal. raku builds a `List` whose elements are exactly
            // the item expressions' containers, so an item that denotes a
            // `Scalar` (`for $x, $y { $_ = 9 }`) keeps the topic writable while
            // any item that is a bare value, an `Array` or a `Hash` has no
            // `Scalar` behind it and makes `$_ = ...` an error at THAT item
            // (`for @a, @b { }`, `for (@a,) { }`, `for 1, 2 { }`). The mark is
            // one per loop, so a mix (`for $x, 2 { }`) answers `false` and the
            // run time judges each item by whether it is a container (#23107).
            Expr::ArrayLiteral(items) => {
                !items.is_empty() && items.iter().all(Self::list_literal_item_is_bare)
            }
            // A `Range` yields immutable endpoints-derived values and never
            // element containers, whatever its endpoints are -- `for $a..$b
            // -> $v is rw` fails to bind in raku exactly as `for 1..2` does.
            Expr::Binary { op, .. } => matches!(
                op,
                crate::token_kind::TokenKind::DotDot
                    | crate::token_kind::TokenKind::DotDotCaret
                    | crate::token_kind::TokenKind::CaretDotDot
                    | crate::token_kind::TokenKind::CaretDotDotCaret
            ),
            // Iterating a `%` variable mints a fresh `Pair` per entry; the
            // topic is that `Pair` itself, with no `Scalar` behind it, so raku
            // rejects `for %h { $_ = 5 }` and `%h.map({ $_ = 9 })`. The Pair
            // OBJECT stays mutable — `for %h { .value = 5 }` writes the hash —
            // which is why this marking must stay SHALLOW (see
            // `ForLoopSpec::source_items_are_bare`'s use site).
            Expr::HashVar(_) => true,
            // Coercers and views that build fresh items rather than handing out
            // the container's element cells. Restricted to `@`/`%` variables so
            // a user-defined method of the same name is not affected.
            //
            // `.List` copies into an immutable `List`; `.keys`/`.pairs`/
            // `.antipairs` mint fresh keys and `Pair`s. Deliberately NOT
            // here: `.list` and `.values`, which raku iterates through the
            // source's own containers (`for @a.list { $_ = 5 }` and
            // `for %h.values { $_ = 5 }` both write through), and `.kv`, every
            // other item of which is such a container.
            Expr::MethodCall {
                target, name, args, ..
            } if args.is_empty()
                && (*name == crate::sym!("keys")
                    || *name == crate::sym!("List")
                    || *name == crate::sym!("pairs")
                    || *name == crate::sym!("antipairs")
                    || *name == crate::sym!("kv")) =>
            {
                *name != crate::sym!("kv")
                    && matches!(target.as_ref(), Expr::ArrayVar(_) | Expr::HashVar(_))
                    || (*name != crate::sym!("keys")
                        && *name != crate::sym!("List")
                        && Self::is_literal_list_receiver(target)
                        && Self::for_iterable_yields_bare_items(target))
            }
            // `.Seq` reifies whatever items its target already has — it mints
            // no fresh ones — so it inherits the target's bareness exactly:
            // `(1,2,3).Seq.map({$_=5})` dies (the target `(1,2,3)` is bare)
            // while `@a.Seq.map({$_=5})` still writes through (the target's
            // own elements are Scalars). Unlike the arm above, this is not
            // restricted to `@`/`%` variables: any expression's `.Seq` shares
            // its target's verdict.
            Expr::MethodCall {
                target, name, args, ..
            } if args.is_empty() && *name == crate::sym!("Seq") => {
                Self::for_iterable_yields_bare_items(target)
            }
            // A view of a LITERAL receiver (`(1,2).values`, `(1,2).kv`,
            // `(1,2).reverse`, `(1,2).sort`): the literal has no element
            // containers to hand out, so the view inherits its bareness. A
            // variable receiver is excluded -- `@a.values` / `@a.sort` alias
            // the array's own cells and are decided at run time
            // (`for_source_is_value_sequence`).
            Expr::MethodCall {
                target, name, args, ..
            } if args.is_empty()
                && (*name == crate::sym!("values")
                    || *name == crate::sym!("list")
                    || *name == crate::sym!("reverse")
                    || *name == crate::sym!("sort"))
                && Self::is_literal_list_receiver(target) =>
            {
                Self::for_iterable_yields_bare_items(target)
            }
            _ => false,
        }
    }

    /// [`Compiler::for_iterable_yields_bare_items`], widened to also answer for
    /// a BARE variable reference by consulting `provably_bare_receiver_vars` —
    /// the compile-time fact recorded at the variable's own declaration (see
    /// that field's doc). Covers the two receiver shapes the purely syntactic
    /// oracle cannot decide on its own: `my @a := (1,2,3); @a.map({$_=5})` and
    /// `my $s = (1,2,3).Seq; $s.map({$_=5})` (issue #7556 section A).
    /// Like [`Compiler::for_iterable_yields_bare_items`], but for deciding
    /// whether a *stored* value (the RHS of a `$`/`@`(bound) declaration or
    /// reassignment) makes that VARIABLE a provably-bare receiver later —
    /// the fact `provably_bare_receiver_vars` caches. The difference is the
    /// bare `Expr::Literal` case: a literal written directly as a `for`
    /// loop's iterable (`for 5 { $_ = 1 }`) has `$_` itself as the bare
    /// item, but once that same literal is STORED in a variable
    /// (`my $a = 1;`), `$a` has its own `Scalar` container forever after —
    /// `for $a {...}` binds to THAT container, never to "a bare 1". Marking
    /// it bare here regressed `for $a -> $x is rw { $x = ... }` for every
    /// scalar ever initialized from a literal
    /// (`t/control/for-scalar-source-alias.t`). Only a genuine multi-item
    /// collection shape — a list literal, a `Range`, `.Seq`/`.List`/... —
    /// makes the STORED value itself bare, and those still go through
    /// [`Compiler::for_iterable_yields_bare_items`]'s other arms unchanged.
    // ast-walkers: allow -- follows the operand that makes the value; an unknown shape answers no
    fn value_expr_denotes_bare_receiver(expr: &Expr) -> bool {
        match expr {
            Expr::Literal(_) => false,
            Expr::Grouped(inner) => Self::value_expr_denotes_bare_receiver(inner),
            other => Self::for_iterable_yields_bare_items(other),
        }
    }

    // ast-walkers: allow -- follows the operand that makes the value; an unknown shape answers no
    pub fn receiver_provably_yields_bare_items(&self, iterable: &Expr) -> bool {
        match iterable {
            Expr::Grouped(inner) => self.receiver_provably_yields_bare_items(inner),
            Expr::ArrayVar(name) => self
                .provably_bare_receiver_vars
                .contains(&format!("@{name}")),
            Expr::Var(name) => self
                .provably_bare_receiver_vars
                .contains(&format!("${name}")),
            _ => Self::for_iterable_yields_bare_items(iterable),
        }
    }

    /// A parenthesised list literal or `Range`, i.e. a receiver that is an
    /// expression rather than a variable.
    // ast-walkers: allow -- a spine: looks through grouping for a list literal
    fn is_literal_list_receiver(e: &Expr) -> bool {
        match e {
            Expr::Grouped(inner) => Self::is_literal_list_receiver(inner),
            Expr::ArrayLiteral(_) => true,
            Expr::Binary { op, .. } => matches!(
                op,
                crate::token_kind::TokenKind::DotDot
                    | crate::token_kind::TokenKind::DotDotCaret
                    | crate::token_kind::TokenKind::CaretDotDot
                    | crate::token_kind::TokenKind::CaretDotDotCaret
            ),
            _ => false,
        }
    }

    /// Whether `iterable` is a list literal with a provably bare item. Unlike
    /// [`Compiler::for_iterable_yields_bare_items`] it says nothing about the
    /// other items.
    // Cost: O(n), n = the literal's items.
    pub(super) fn list_literal_has_bare_items(iterable: &Expr) -> bool {
        // `|(1, 2)` hands out the literal's own items.
        let mut iterable = iterable.peel_parens();
        while let Expr::Unary {
            op: crate::token_kind::TokenKind::Pipe,
            expr,
            ..
        } = iterable
        {
            iterable = expr.peel_parens();
        }
        matches!(iterable, Expr::ArrayLiteral(items)
        if items.iter().any(|item| {
            Self::list_literal_item_is_bare(item) || Self::choice_has_bare_operand(item)
        }))
    }

    /// Whether one ITEM of a list literal is provably not a `Scalar` container
    /// — see the `Expr::ArrayLiteral` arm of
    /// [`Compiler::for_iterable_yields_bare_items`]. Conservative: an
    /// unrecognised shape answers `false`, which only leaves today's writable
    /// topic in place instead of inventing a throw raku does not have.
    // ast-walkers: allow -- follows the operand that makes the value; an unknown shape answers no
    fn list_literal_item_is_bare(item: &Expr) -> bool {
        match item {
            Expr::Grouped(inner) => Self::list_literal_item_is_bare(inner),
            // `(@a,)` / `(%h,)`: the item IS the Array/Hash, which is a
            // container but not a `Scalar`, so `$_ = 5` is still refused.
            Expr::ArrayVar(_) | Expr::HashVar(_) => true,
            // `(@a[0, 1],)`, `((1, 2),)`: the item is a List, not the
            // containers it holds (#23213).
            Expr::Index { index, .. } => Self::for_index_is_slice(index),
            Expr::MultiDimIndex { dimensions, .. } => {
                dimensions.iter().any(Self::multidim_dim_is_slice_syntax)
            }
            Expr::ArrayLiteral(_) => true,
            // A `Range` item yields the Range object itself here, and an
            // arithmetic/string operator mints a fresh value whatever its
            // operands are (`for $x + 1, $y { }`), so unlike
            // `expr_yields_container_less_value` — which must stay conservative
            // about what an operand denotes — the operands need no inspection.
            Expr::Binary { op, .. } => matches!(
                op,
                crate::token_kind::TokenKind::DotDot
                    | crate::token_kind::TokenKind::DotDotCaret
                    | crate::token_kind::TokenKind::CaretDotDot
                    | crate::token_kind::TokenKind::CaretDotDotCaret
                    | crate::token_kind::TokenKind::Plus
                    | crate::token_kind::TokenKind::Minus
                    | crate::token_kind::TokenKind::Star
                    | crate::token_kind::TokenKind::Slash
                    | crate::token_kind::TokenKind::Percent
                    | crate::token_kind::TokenKind::StarStar
                    | crate::token_kind::TokenKind::Tilde
            ),
            other => Self::expr_yields_container_less_value(other),
        }
    }

    /// Whether `expr` provably evaluates to a value that has no container of
    /// its own — a literal, or the result of an operator or a method that
    /// always makes a new value.
    ///
    /// Used to decide whether a bare block invoked as `$b(EXPR)` binds its
    /// implicit `$_` to something assignable: raku rejects `{ $_ = 5 }(7)`
    /// ("Cannot assign to an immutable value") but accepts `{ $_ = 9 }($v)`
    /// and `{ $_ = 9 }(@a[0])`, which alias the caller's container. Deliberately
    /// conservative — anything that could denote an lvalue (a variable, a
    /// subscript, an attribute, any other call) answers `false`, so a missed
    /// shape only leaves today's behaviour in place instead of inventing a
    /// throw raku does not have.
    // Cost: O(d), d = nesting of parentheses and prefix operators.
    // ast-walkers: allow -- follows the operand that makes the value; an unknown shape answers no
    pub fn expr_yields_container_less_value(expr: &Expr) -> bool {
        use crate::token_kind::TokenKind;
        const ANSWERS_A_VALUE: &[&str] = &[
            "abs", "elems", "chars", "uc", "lc", "tc", "fc", "succ", "pred", "Int", "Num", "Rat",
            "Str", "Bool", "Numeric", "floor", "ceiling", "round", "truncate", "sqrt", "sign",
            "chr", "ord", "join", "raku", "gist", "defined", "end",
        ];
        match expr {
            Expr::Grouped(inner) => Self::expr_yields_container_less_value(inner),
            // `$x.self` hands out the value, not `$x`.
            Expr::MethodCall { name, args, .. }
                if args.is_empty() && *name == crate::sym!("self") =>
            {
                true
            }
            // A container-valued literal is excluded: `[1,2]`/`{a=>1}` are
            // containers whose elements stay assignable.
            Expr::Literal(v) => !matches!(
                v.view(),
                crate::ast::LitView::Array { .. } | crate::ast::LitView::Hash { .. }
            ),
            Expr::Unary { op, expr, .. } => {
                matches!(op, TokenKind::Minus | TokenKind::Plus | TokenKind::Bang)
                    && Self::expr_yields_container_less_value(expr)
            }
            // An arithmetic/string operator always mints a fresh value.
            Expr::Binary { op, .. } => {
                matches!(
                    op,
                    TokenKind::Plus
                        | TokenKind::Minus
                        | TokenKind::Star
                        | TokenKind::Slash
                        | TokenKind::Percent
                        | TokenKind::StarStar
                        | TokenKind::Tilde
                )
            }
            Expr::StringInterpolation(_) => true,
            // These answer a number, a string or a truth value.
            Expr::MethodCall { name, .. } => ANSWERS_A_VALUE.contains(&name.as_str()),
            _ => false,
        }
    }

    // ast-walkers: allow -- a spine: follows the iterable down to the variable it reads
    fn for_iterable_source_name(iterable: &Expr) -> Option<String> {
        match iterable {
            Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_) => iterable.container_var_key(),
            Expr::ArrayLiteral(items) if items.len() == 1 => items[0].container_var_key(),
            // `for ($s)` is `for $s`.
            Expr::Grouped(inner) if matches!(inner.as_ref(), Expr::Var(_)) => {
                inner.container_var_key()
            }
            // The items of `@a.pairs.reverse` are pairs, not elements of `@a`:
            // written back, they replaced the elements.
            Expr::MethodCall { target, .. }
                if matches!(
                    target.peel_parens(),
                    Expr::MethodCall { name, args, .. }
                        if args.is_empty()
                            && (*name == crate::sym!("pairs") || *name == crate::sym!("kv"))
                ) =>
            {
                None
            }
            // Handle @a.values, @a.kv, @a.pairs, $pair.value → source is @a / $pair
            Expr::MethodCall {
                target, name, args, ..
            } if args.is_empty()
                && (*name == crate::sym!("values")
                    || *name == crate::sym!("kv")
                    || *name == crate::sym!("value")
                    || *name == crate::sym!("pairs")) =>
            {
                Self::for_iterable_source_name(target)
            }
            // Handle @a.reverse → source is @a (reversed)
            Expr::MethodCall {
                target, name, args, ..
            } if args.is_empty()
                && (*name == crate::sym!("reverse") || *name == crate::sym!("sort")) =>
            {
                Self::for_iterable_source_name(target)
            }
            // `@$h` desugars to `($h).list`: the loop iterates the scalar's
            // inner array and must alias its elements (`$_ .= uc for @$hdr`
            // uppercases in place — Text::CSV's header munge). Tag the source
            // SIGILED ("$h") so the runtime's per-element writeback recognizes
            // the deref'd-container shape, while the whole-topic scalar
            // writeback (keyed on the bare name, `for $x {...}`) stays off.
            // `@a.list` re-tags the array itself, same as bare `for @a`.
            Expr::MethodCall {
                target, name, args, ..
            } if args.is_empty() && *name == crate::sym!("list") => {
                let inner = match target.as_ref() {
                    Expr::Grouped(g) => g.as_ref(),
                    other => other,
                };
                match inner {
                    // `@$0` reads `$/[0]`: no binding is named `$0`, so a
                    // tag would only send each loop entry on a by-name walk
                    // of the whole env chain that finds nothing (#18416).
                    // The capture's element containers alias on their own.
                    Expr::Var(name) if name.bytes().all(|b| b.is_ascii_digit()) => None,
                    Expr::Var(name) => Some(crate::env::sigiled_scalar_name(name)),
                    Expr::ArrayVar(name) => Some(format!("@{}", name)),
                    _ => None,
                }
            }
            _ => None,
        }
    }

    /// Whether the iterable is an explicit `.list` call on a scalar variable.
    ///
    /// `@$x` is desugared to a grouped `$x.list` call too, but it is a
    /// positional dereference: a scalar holding a plain value has no
    /// writable element for that spelling. The ungrouped `$x.list` form is
    /// different for a single plain value — Raku's List contains the scalar's
    /// own container, which an `is rw` loop parameter must alias.
    fn for_iterable_is_scalar_list_source(iterable: &Expr) -> bool {
        matches!(
            iterable,
            Expr::MethodCall {
                target, name, args, ..
            } if args.is_empty()
                && *name == crate::sym!("list")
                && matches!(target.as_ref(), Expr::Var(_))
        )
    }

    /// What the loop does with a `Failure` its iterable evaluates to.
    // Cost: O(d), d = parentheses around the iterable.
    fn for_failed_source(&self, iterable: &Expr) -> crate::opcode::FailedSource {
        use crate::opcode::FailedSource;
        use crate::token_kind::TokenKind;
        match iterable.peel_parens() {
            // These answer one of their operands, container included.
            Expr::Binary {
                op: TokenKind::AndAnd | TokenKind::OrOr | TokenKind::SlashSlash,
                ..
            } => FailedSource::IsItem,
            // A sigilless variable may stand for a container.
            Expr::BareWord(name) if self.names_sigilless_binding(name) => FailedSource::IsItem,
            Expr::Call { .. }
            | Expr::BareWord(_)
            | Expr::Unary { .. }
            | Expr::Binary { .. }
            | Expr::CallOn { .. } => FailedSource::Throws,
            Expr::MethodCall { name, .. } if *name != crate::sym!("item") => FailedSource::Throws,
            Expr::Index { .. } | Expr::SymbolicDeref { .. } => FailedSource::ThrowsIfMissing,
            _ => FailedSource::IsItem,
        }
    }

    /// Check if the for-loop iterable involves a `.reverse` call on a container.
    fn for_iterable_is_reversed(iterable: &Expr) -> bool {
        matches!(
            iterable,
            Expr::MethodCall { name, args, .. }
                if args.is_empty() && *name == crate::sym!("reverse")
        )
    }

    /// Extract per-element variable names when the iterable is a list of
    /// scalar variables (e.g. `($a, $b, $c)`). Returns an empty vec otherwise.
    /// The bare array variable name for a `for @a` loop (iterable is a single
    /// plain `@`-variable), used for live-array iteration. `None` for anything
    /// else (a transform, a literal list, a scalar, an index expression, …).
    fn for_single_array_source(iterable: &Expr) -> Option<String> {
        match iterable {
            Expr::ArrayVar(name) => Some(name.clone()),
            _ => None,
        }
    }

    /// Bake the local slot for a `for @a` live-array source (§1.5). The source
    /// is an `@`-variable by construction (`for_single_array_source` only
    /// matches `Expr::ArrayVar`), so the `@`-sigiled local key is tried FIRST:
    /// a bare-name-first lookup resolved `for @in` to a same-named scalar
    /// param `$in` (scalar locals are stored sigil-less), making the VM's
    /// live-array growth check read the wrong container and re-run the last
    /// iteration (Text::CSV 90_csv.t emitted the final row twice).
    /// `None` when the source is not a local (keeps the VM's env fallback).
    fn for_single_array_source_local(&self, source: &Option<String>) -> Option<u32> {
        let name = source.as_ref()?;
        self.local_map
            .get(&format!("@{name}"))
            .or_else(|| self.local_map.get(name))
            .copied()
    }

    /// Bake the local slot for each per-element writeback target of a
    /// `for ($a, $b, $c) { ... }` loop (§1.5). `None` for a name that has no
    /// local slot at this point (`our`/global/undeclared), which keeps the
    /// runtime by-name writeback path. Parallel to the `source_var_names` list.
    fn for_source_var_locals(&self, names: &[String]) -> Vec<Option<u32>> {
        names
            .iter()
            .map(|name| {
                if name.is_empty() {
                    // A non-variable position of a mixed source list; there is
                    // nothing to write back to.
                    return None;
                }
                self.local_map.get(name).copied()
            })
            .collect()
    }

    fn for_iterable_var_names(iterable: &Expr) -> Vec<String> {
        // A single *parenthesized* scalar (`for ($x) -> $v is rw`) writes back to
        // `$x`; a bare `for $x` does not, so this stays keyed on the marker the
        // parser records for `(...)` rather than on the variable alone.
        if let Expr::Grouped(inner) = iterable
            && let Expr::Var(name) = inner.peel_parens()
        {
            return vec![name.clone()];
        }
        if let Expr::ArrayLiteral(items) = iterable.peel_parens() {
            // A MIXED list (`for $a, 1000, $b, 1_000_000 -> \x, $value`) still
            // has writable sources at the variable positions; a position that is
            // not a plain variable gets the empty name, which every consumer
            // skips. Returning nothing for the whole list -- as this used to --
            // dropped the write-through for `$a`/`$b` entirely.
            // The names go by the position in the source; the loop uses them only
            // when it runs over as many items (`|@l` may give any number).
            let names: Vec<String> = items
                .iter()
                .map(|item| match item.peel_parens() {
                    Expr::Var(name) => name.clone(),
                    _ => String::new(),
                })
                .collect();
            if names.iter().any(|n| !n.is_empty()) {
                return names;
            }
        }
        Vec::new()
    }

    /// Detect if the iterable is a `.kv` method call (key-value pairs).
    fn for_iterable_is_kv(iterable: &Expr) -> bool {
        matches!(
            iterable,
            Expr::MethodCall { name, args, .. }
                if args.is_empty() && *name == crate::sym!("kv")
        )
    }

    /// Detect if the for-loop iterable's outermost transform yields `Pair`
    /// objects that *wrap* the source element (`.pairs`/`.antipairs`), so the
    /// loop variable is a `Pair`, not the element. The per-element source
    /// writeback must be disabled for these (it would overwrite the element
    /// with the Pair); the Pair's rw `.value` alias propagates instead.
    /// `.kv`/`.values` are excluded (`.values` IS the element; `.kv` has its
    /// own `kv_mode` writeback).
    fn for_iterable_wraps_pair(iterable: &Expr) -> bool {
        matches!(
            iterable,
            Expr::MethodCall { name, args, .. }
                if args.is_empty() && (*name == crate::sym!("pairs") || *name == crate::sym!("antipairs"))
        )
    }

    /// Detect `%h.values` / `$b.values` on a variable: the loop variable aliases
    /// the container's *value*, so a plain (`$_` / named) topic writeback must
    /// update the source by key order. `$_ = X for %h.values` mutates `%h`;
    /// `$_ = X for $b.values` mutates a mutable QuantHash (MixHash/BagHash). The
    /// VM branches on the runtime container type (Hash vs Mix/Bag/Set). Bare
    /// `for %h` iterates Pairs (no value writeback) and `.keys` yields read-only
    /// keys, so this is intentionally narrow: only the `.values` transform.
    /// (`@a.values` already writes back via the `@`-source path; the flag is a
    /// harmless no-op there.)
    fn for_iterable_is_values_alias(iterable: &Expr) -> bool {
        if let Expr::MethodCall {
            target, name, args, ..
        } = iterable
            && args.is_empty()
            && *name == crate::sym!("values")
        {
            return Self::for_iterable_source_name(target).is_some();
        }
        false
    }

    /// Whether `$x` is a scalar *item container* — the thing that makes
    /// `for $x` iterate once and `@a = $x` produce a one-element array.
    /// `constant $x` and a `:=`-bind to a non-itemized value install no Scalar
    /// container, and neither do the `$=...` Pod document variables: rakudo's
    /// `$=pod` is an `Array` bound to the collected document, so `for $=pod`
    /// iterates the `Pod::*` blocks rather than yielding the whole document
    /// once (`todo/tickets/dollar-equals-pod-item-not-iterable-block-object`).
    /// `$0` is `$/[0]`, which is a list when its group is repeated:
    /// `for $0` runs once per repeat.
    pub(super) fn scalar_var_is_item_container(&self, name: &str) -> bool {
        !name.starts_with('=')
            && !name.bytes().all(|b| b.is_ascii_digit())
            && !self.constant_vars.contains(name)
            && !self.noncontainer_bound_vars.contains(name)
            && !self.is_bare_param(name)
            && !self.captured_noncontainer_bound_var(name)
    }

    /// Whether `$rhs` — the right-hand side of a scalar `:=` bind — is NOT one of
    /// the container-less bound scalars, so the bind inherits its item container.
    // Cost: O(1).
    pub(super) fn scalar_var_is_bound_item(&self, rhs: &str) -> bool {
        !rhs.bytes().all(|b| b.is_ascii_digit())
            && !self.noncontainer_bound_vars.contains(rhs)
            && !self.captured_noncontainer_bound_var(rhs)
    }

    /// Whether `name` is a free variable here that an enclosing scope `:=`-bound
    /// without a Scalar container. A name this compiler declares itself (a
    /// parameter, a `my`, a loop variable) is that declaration's, not the
    /// enclosing one's, so `local_map` hides the inherited fact.
    // Cost: O(1).
    fn captured_noncontainer_bound_var(&self, name: &str) -> bool {
        self.enclosing_noncontainer_bound_vars.contains(name) && !self.local_map.contains_key(name)
    }

    /// Record a signature's container-less `$` parameters in
    /// [`Self::decont_scalar_params`] (see [`crate::vm::ScalarParamBind`]).
    fn note_decont_scalar_params(&mut self, param_defs: &[crate::ast::ParamDef]) {
        for pd in param_defs {
            if let Some(parts) = &pd.sub_signature {
                self.note_scalar_parts(parts, renamed_as_writable(pd));
            }
            // An `is raw` `$` parameter binds the argument itself (#21427):
            // a Scalar argument keeps its item, but an Array, Range, Seq or
            // Set argument has no Scalar around it, so the bound value's own
            // itemization decides, as for a decontainerizing bind.
            let raw_scalar = !pd.sigilless
                && !pd.is_invocant
                && !pd.name.starts_with(['@', '%', '&'])
                && pd.traits.iter().any(|t| t == "raw");
            self.note_nominal_scalar_param(pd);
            self.note_writable_scalar_param(pd);
            if !pd.name.is_empty()
                && (raw_scalar
                    || crate::param_bind_shape::scalar_param_bind(pd)
                        == crate::param_bind_shape::ScalarParamBind::Decont)
            {
                self.decont_scalar_params.insert(pd.name.clone());
            }
            if !pd.name.is_empty()
                && !pd.sigilless
                && !pd.slurpy
                && !pd.double_slurpy
                && !pd.is_invocant
                && !pd.name.starts_with(['@', '%'])
                && !pd
                    .traits
                    .iter()
                    .any(|t| matches!(t.as_str(), "rw" | "raw" | "copy"))
            {
                self.readonly_scalar_params.insert(pd.name.clone());
            }
        }
    }

    /// Record how the `$` parts of a destructured parameter are bound: an
    /// `is raw` part (`($a is raw, $b)`) as an `is raw` parameter is, a part
    /// without a trait as a read-only one. `writable`: the parts are the new
    /// name of a named parameter whose own trait makes it writable.
    // Cost: O(p * t), p = parts, nested ones included, t = traits of each.
    fn note_scalar_parts(&mut self, parts: &[crate::ast::ParamDef], writable: bool) {
        for pd in parts {
            let scalar = !pd.name.is_empty()
                && !pd.sigilless
                && !pd.slurpy
                && !pd.double_slurpy
                && !pd.name.starts_with(['@', '%', '&']);
            let has = |names: &[&str]| pd.traits.iter().any(|t| names.contains(&t.as_str()));
            if scalar && has(&["raw"]) {
                self.decont_scalar_params.insert(pd.name.clone());
            }
            if scalar && !writable && !has(&["rw", "raw", "copy"]) {
                self.readonly_scalar_params.insert(pd.name.clone());
            }
            if let Some(nested) = &pd.sub_signature {
                self.note_scalar_parts(nested, writable || renamed_as_writable(pd));
            }
        }
    }

    fn normalize_for_iterable(&self, iterable: &Expr) -> Expr {
        match iterable {
            // Scalar variables are item containers in `for` and should not be flattened.
            // Exception: `constant $x`, a `:=`-bound-to-non-itemized `$x` and the
            // `$=...` Pod document variables bind without a Scalar container, so
            // `for $x` iterates the elements (like sigilless variables).
            Expr::Var(name) if name != "_" && self.scalar_var_is_item_container(name) => {
                Expr::ArrayLiteral(vec![iterable.clone()])
            }
            // A parenthesized single scalar (`for ($x)`) reaches here as
            // `Grouped(Var)`; iterate it once, exactly like the bare `for $x`.
            Expr::Grouped(inner)
                if matches!(inner.as_ref(), Expr::Var(name)
                    if self.scalar_var_is_item_container(name)) =>
            {
                Expr::ArrayLiteral(vec![(**inner).clone()])
            }
            // `for &c`: the one item is the variable `&c`.
            _ if self.code_variable_key(iterable).is_some() => {
                Expr::ArrayLiteral(vec![iterable.peel_parens().clone()])
            }
            _ => iterable.clone(),
        }
    }

    /// Compile a compilation unit.
    ///
    /// Constant folding (ADR-0006 §2.1) is only valid while no user-defined
    /// operator is declared in the unit — a `sub infix:<+>` overrides even
    /// native `Int + Int`. Declarations can hide anywhere (a nested block, a sub
    /// body, a class body), so instead of statically walking the AST for them,
    /// the declaration sites flag the shared `FoldCtx` as they are compiled and
    /// the unit is recompiled here, folding disabled, if one turned up after
    /// something had already been folded. Only files that declare operators pay
    /// the second pass.
    pub fn compile(&mut self, stmts: &[Stmt]) -> (CompiledCode, CompiledFns) {
        let _session = compile_session::enter();
        let lexical = (self.is_mainline && self.current_package == "GLOBAL")
            .then(|| core_named_types::as_lexical(stmts))
            .flatten();
        let stmts = lexical.as_deref().unwrap_or(stmts);
        let resolved = module_variable::with_module_variable(stmts);
        let stmts = resolved.as_deref().unwrap_or(stmts);
        let repeated = repeated_constants::as_lexical(stmts);
        let stmts = repeated.as_deref().unwrap_or(stmts);
        // A unit's own descriptor is minted inside its session, so a cached
        // module's `<unit>` keeps the id a fresh compile gives it
        // (ADR-21159). A nested chunk compiler keeps the descriptor its
        // parent gave it.
        if self
            .code
            .static_info
            .as_ref()
            .is_none_or(|info| info.outer.is_none())
        {
            self.code.static_info = Some(crate::static_code_info::StaticCodeInfo::unit());
        }
        // An `EVAL`'d unit's own `use v6.x` is in force only from here on.
        self.code.caller_topic_dynamic = Self::caller_topic_dynamic_now();
        self.code.blocks_own_match_var = Self::blocks_own_match_var_now();
        self.code.unit_mainline = self.is_mainline;
        if self.pure_expression_unit {
            return self.compile_pure_unit(stmts);
        }
        // Subroutines are hoisted and compiled before the mainline executes
        // its declarations. Seed constant type aliases from the source AST so
        // native local storage decisions do not depend on runtime declaration
        // order (for example, `constant time = int64` used by a sub body).
        self.seed_type_aliases(stmts);
        self.seed_outer_write_names(stmts);
        self.rebound_scalars = std::sync::Arc::new(rebound_scalars::rebound_scalars(stmts));
        self.note_unit_our_names(stmts);
        self.unit_writes = std::sync::Arc::new(late_writes::unit_writes(stmts));
        if !self.fold_root {
            return self.compile_unit(stmts);
        }
        if !retry_scan::may_retry(stmts) {
            #[cfg(debug_assertions)]
            let (ctx, uses) = (
                std::sync::Arc::clone(&self.fold_ctx),
                std::sync::Arc::clone(&self.unit_use_ctx),
            );
            let compiled = self.compile_unit(stmts);
            #[cfg(debug_assertions)]
            assert!(
                !(ctx.is_enabled() && ctx.needs_refold_pass())
                    && uses.nested_modules(stmts).is_empty(),
                "retry_scan judged a unit that asked for its retry pass"
            );
            return compiled;
        }
        let pristine = self.clone();
        let ctx = std::sync::Arc::clone(&self.fold_ctx);
        let uses = std::sync::Arc::clone(&self.unit_use_ctx);
        let compiled = self.compile_unit(stmts);
        let needs_refold = ctx.is_enabled() && ctx.needs_refold_pass();
        // The same second pass also carries the BEGIN-time preload prologue
        // (GH-8201): a `use` nested in a block is only discovered once that
        // block has been compiled, which is after the head of the unit has
        // been emitted. Only a unit that actually holds a nested `use` — or
        // that folded against a later operator declaration — pays for it.
        let preloads = uses.nested_modules(stmts);
        if !needs_refold && preloads.is_empty() {
            return compiled;
        }
        let mut retry = pristine;
        retry.fold_ctx = std::sync::Arc::new(ctx.for_retry(needs_refold));
        retry.unit_use_ctx = std::sync::Arc::new(begin_use::UnitUseCtx::default());
        if !preloads.is_empty() {
            retry.begin_preload_lib_paths = begin_use::literal_lib_paths(stmts);
            retry.begin_preloads = preloads;
            retry.begin_preloads_required = begin_use::search_path_is_known(stmts);
        }
        retry.compile_unit(stmts)
    }

    /// Hand out the compiled chunk and routines, leaving empty ones behind:
    /// the compiler is driven by reference, so its ~10 KB state is never
    /// moved per compile (#22586).
    fn take_compiled(&mut self) -> (CompiledCode, CompiledFns) {
        (
            std::mem::replace(&mut self.code, CompiledCode::new()),
            std::mem::take(&mut self.compiled_functions),
        )
    }

    /// Record every sigilless `constant Name = Type` alias in the unit, at any
    /// depth (`body_scans::type_aliases`).
    // Cost: O(n), n = size of `stmts`.
    fn seed_type_aliases(&mut self, stmts: &[Stmt]) {
        for (name, target) in body_scans::type_aliases(stmts) {
            self.type_aliases.insert(name, target);
        }
    }

    /// Whether `stmts` holds a `LEAVE` / `KEEP` / `UNDO` phaser: a written one,
    /// or the replay a unit-level variable trait queues
    /// (`begin_prologue::lift_unit_var_traits`), whose phasers
    /// `Variable.block.add_phaser` filed run when an EVAL'd unit ends (#17202).
    // Cost: O(n), n = statements.
    fn has_exit_phasers(stmts: &[Stmt]) -> bool {
        stmts.iter().any(|s| {
            matches!(
                s,
                Stmt::Phaser {
                    kind: PhaserKind::Leave | PhaserKind::Keep | PhaserKind::Undo,
                    ..
                }
            )
        })
    }

    fn compile_unit(&mut self, stmts: &[Stmt]) -> (CompiledCode, CompiledFns) {
        // Hoist top-level `use Test` declarations to the front (Raku `use` is
        // BEGIN-time, so test functions are available throughout the file even
        // when `plan`/`ok` appear textually before `use Test;`).
        let test_hoisted;
        let stmts = if let Some(r) = Self::hoist_test_use_decls(stmts) {
            test_hoisted = r;
            &test_hoisted[..]
        } else {
            stmts
        };
        // Reorder stub class declarations so real definitions come right
        // after stubs (Raku class declarations are compile-time).
        let reordered;
        let stmts = if let Some(r) = Self::reorder_stub_class_decls(stmts) {
            reordered = r;
            &reordered[..]
        } else {
            stmts
        };
        // A unit is a code object like a routine: its own `use fatal` covers
        // all of it.
        self.enter_fatal_scope(stmts);
        // A placeholder variable ($^x, @_, ...) directly in the mainline is
        // outside any sub or block -> X::Placeholder::Mainline. Emit the Die
        // first so it fires before any other statement runs. An attribute
        // (`$!x`) is refused in the program's own unit only: an `END` of a
        // method and a sub of a role body also compile as a mainline here.
        if self.is_mainline
            && (self.emit_regex_code_block_placeholder_die(stmts)
                || self.emit_stray_block_placeholder_die(stmts)
                || (self.lexical_scope_known && self.emit_mainline_attribute_die(stmts)))
        {
            self.code.compute_needs_env_sync();
            return self.take_compiled();
        }
        if self.is_mainline
            && let Some(ph) = crate::ast::collect_undeclared_placeholders(stmts)
                .into_iter()
                .next()
        {
            let err = crate::method_signature_shared::placeholder_scope_error("mainline", &ph);
            let idx = self.code.add_constant(err);
            self.code.emit(OpCode::LoadConst(idx));
            self.code.emit(OpCode::Die {
                user_throw: false,
                list_arg: false,
            });
            self.code.compute_needs_env_sync();
            return self.take_compiled();
        }
        // A `unit module Foo;` puts the whole rest of the compilation unit in
        // package Foo. Switch the *runtime* package before the hoist pass, not
        // when the declaration's own opcodes run: the hoisted `RegisterSub`s are
        // emitted first, and registration is keyed off the runtime package, so
        // hoisting under GLOBAL would install a second, bare-named copy of every
        // routine that stays callable from the consumer's scope (PLAN 8.22).
        // The compiler's own `current_package` is still switched by the
        // declaration itself, so this must not qualify anything here.
        // Routines declared *textually above* the `unit module` line are not in
        // the module: the declaration only packages "the rest of the scope", so
        // what precedes it stays in the compilation unit's outer (GLOBAL)
        // scope. That positional rule is the whole mechanism behind a custom
        // `sub EXPORT`, which a module must declare above its `unit module`
        // line for `use` to find it (`apply_module_export` looks up
        // `GLOBAL::EXPORT`); hoisting the prefix under the package registered
        // it as `Foo::EXPORT` and the export sub was silently never called.
        let body_slots = self.seed_shadowed_body_lexicals(stmts);
        if !self.pure_expression_unit {
            self.hoist_unit_declarations(stmts);
        }
        // A block body compiled as its own chunk (a `.map`/`.grep` callback)
        // runs its `FIRST` phasers at entry, as a closure body does.
        let mut succeed_taker = None;
        if self.top_level_is_block_body {
            self.emit_first_phasers(stmts, true);
            succeed_taker = self.emit_succeed_taker_of_body(stmts);
        }
        // If the top-level body contains a CATCH or CONTROL block, wrap in
        // an implicit try so the phaser can observe exceptions / control
        // signals from the surrounding statements.
        // Raku loads every `use`d compunit at BEGIN time. A `use` nested in a
        // block compiles to a runtime load at the block's own position, so its
        // packages are hoisted here instead — see [`begin_use`].
        self.emit_begin_preloads();
        let has_catch = stmts
            .iter()
            .any(|s| matches!(s, Stmt::Catch(_) | Stmt::Control(_)));
        if has_catch {
            // The handler covers the sinking of the program's last statement.
            if self.unit_tail_sinks {
                self.compile_implicit_try_sunk(stmts);
            } else {
                self.compile_implicit_try(stmts);
            }
            self.emit_unit_tail_result();
        } else if (self.is_routine && Self::has_block_enter_leave_phasers(stmts))
            || (self.in_eval_unit && Self::has_exit_phasers(stmts))
        {
            // An EVAL'd unit is a scope of its own whose exit phasers run when
            // it ends, wherever the EVAL was called from. Its BEGIN-time prologue
            // runs before the scope opens: an ENTER phaser a prologue trait
            // queued must find the queue filled.
            let split = stmts
                .iter()
                .position(|s| matches!(s, Stmt::BeginPrologueEnd))
                .filter(|_| self.in_eval_unit)
                .map_or(0, |end| end + 1);
            for stmt in &stmts[..split] {
                self.compile_stmt_of_sunk_block(stmt);
            }
            // An EVAL'd unit returns its tail value on the VM stack
            // (`unit_tail_on_stack`), not through the topic: routing it through
            // `$_` left whatever else the stack held as the unit's value
            // (#17202: a lifted variable trait's replayed exit phasers).
            let mode = if self.in_eval_unit && self.unit_tail_on_stack {
                PhaserBlockResult::Push
            } else {
                PhaserBlockResult::ReturnViaTopic
            };
            self.compile_phaser_block_scope(&stmts[split..], mode);
        } else {
            // The statement whose value the unit evaluates to. Not simply the
            // last one: reordering hoists a declaration (`constant X = 5`)
            // ahead of the `SetLine` marker that preceded it, which then
            // trails it and would take the tail's value with it.
            let tail_index =
                crate::ast::last_value_stmt_index(stmts, crate::ast::TailSkip::Markers);
            for (i, stmt) in stmts.iter().enumerate() {
                let is_last = Some(i) == tail_index
                    && !(self.body_statement_unit
                        && matches!(stmt, Stmt::Block(_) | Stmt::If { .. }));
                // A sunk tail expression or call compiles exactly as any other
                // statement, `SinkPop` included (`unit_tail_sinks`).
                // A tail bare `{ ... }` is sunk the same way: compiled as a
                // value, its own tail statement would be (`{ $_ = 'x'; /x/ }`
                // as the program's last statement left its regex unmatched).
                // A labelled tail (`FOO: 42`) is its statement (#18283).
                let stmt = if is_last {
                    self.strip_tail_labels(stmt)
                } else {
                    stmt
                };
                let sunk_tail = self.unit_tail_sinks
                    && matches!(
                        stmt,
                        Stmt::Expr(_)
                            | Stmt::Call { .. }
                            | Stmt::Block(_)
                            | Stmt::If { .. }
                            | Stmt::Given { .. }
                    );
                let is_last = is_last && !sunk_tail;
                // `also is TRAIT;` of a unit package applies a trait; it has no value.
                let declares_trait =
                    self.in_unit_package && crate::parser::stmt_also_is(stmt).is_some();
                if is_last && !declares_trait {
                    match stmt {
                        Stmt::Expr(expr) => {
                            // Tail expression becomes the body value -> escapes.
                            // (`compile_routine_tail_expr`: an `is rw` routine
                            // body recompiled through the interpreter carrier
                            // still returns its tail's container, ADR-0059.)
                            let compile = |c: &mut Self| {
                                c.with_escape(true, |c| c.compile_routine_tail_expr(expr));
                            };
                            // A constant is its value (`constant c = 4`), and
                            // `Array.[0]` reads a type object.
                            let named = match expr {
                                Expr::Index { target, .. } => target.as_ref(),
                                _ => expr,
                            };
                            if matches!(named, Expr::BareWord(name)
                                if !self.sigilless_locals.contains(name.as_str())
                                    && !self.enclosing_sigilless.contains(name.as_str()))
                            {
                                compile(self);
                            } else {
                                self.with_eval_container_tail(compile);
                            }
                            self.emit_unit_tail_result();
                            continue;
                        }
                        // A sigilless target's store consumes the assigned value
                        // (`SetGlobal`), so a unit ending in `p = 8` (`EVAL 'p = 8'`,
                        // a REPL chunk `_ = _1`) was Nil where raku's assignment
                        // yields the container. Route it through the expression
                        // form, as a block's value-final assignment does (#16947).
                        Stmt::Assign {
                            name,
                            expr,
                            op: op @ (AssignOp::Assign | AssignOp::Bind),
                            target_is_sigilless: true,
                        } => {
                            self.compile_expr(&Expr::AssignExpr {
                                name: crate::term_names::bareword_target_key(name),
                                expr: Box::new(expr.clone()),
                                is_bind: matches!(op, AssignOp::Bind),
                            });
                            self.emit_unit_tail_result();
                            continue;
                        }
                        // An `EVAL`'d unit ending in an assignment statement
                        // (`EVAL q[my $q; $q = 5]`) is the assigned variable's
                        // value, as a routine body's tail assignment is. The
                        // statement leaves nothing on the stack, so the unit
                        // used to answer whatever `$_` held (#20797).
                        Stmt::Assign { name, .. } if self.unit_tail_on_stack => {
                            self.compile_stmt(stmt);
                            self.with_eval_container_tail(|c| {
                                c.emit_tail_var_stmt_value(stmt, name, true);
                            });
                            self.emit_unit_tail_result();
                            continue;
                        }
                        Stmt::Call { name, args, .. } => {
                            // Tail call: its value is the body result, whether
                            // the args are positional-only or carry named/slip
                            // args (compile_tail_stmt_call_value handles both).
                            self.compile_tail_stmt_call_value(*name, args);
                            self.emit_unit_tail_result();
                            continue;
                        }
                        Stmt::Block(body) | crate::ast::sequence!(body) => {
                            // ADR-0048 D3/D6: a tail bare `{ ... }` statement is
                            // still a Block invoked with zero arguments, so it
                            // gets raku's arity failure -- retiring the ad-hoc
                            // "Implicit placeholder parameters are not available
                            // in bare nested blocks" string that used to live
                            // here. `SyntheticBlock` is a parser desugar wrapper,
                            // not a source block, so it is excluded: its
                            // placeholders belong to the enclosing routine.
                            if matches!(stmt, Stmt::Block(_))
                                && self.emit_inlined_body_placeholder_binds(body, ArgSupply::None)
                            {
                                continue;
                            }
                            // A tail block carrying ENTER/LEAVE/KEEP/UNDO/PRE/POST
                            // phasers must run them: inlining (below) drops the
                            // phasers entirely (e.g. a trailing `{ ...; LEAVE
                            // unlink $f }` never cleaned up). Route it through a
                            // real `BlockScope` instead, which also delivers the
                            // block value via the topic (matching the SetTopic the
                            // inline path emits).
                            if Self::needs_phaser_block_scope(body) {
                                self.compile_unhoisted_phaser_block(
                                    body,
                                    PhaserBlockResult::ReturnViaTopic,
                                );
                                continue;
                            }
                            // A genuine source `{ ... }` is a Raku callframe; a
                            // compiler-synthesized block is not.
                            if matches!(stmt, Stmt::Block(_)) {
                                self.compile_unit_tail_bare_block(body);
                            } else {
                                // `stmt` is a `SyntheticBlock` here (e.g. the
                                // parser's wrapper for a tail `my $*x := ...`
                                // bind) -- a compiler wrapper, not a real
                                // lexical scope. Use the transparent helper so
                                // an earlier dynamic-var read anywhere in this
                                // mainline is still visible to the wrapped
                                // declaration's own X::Dynamic::Postdeclaration
                                // check.
                                self.compile_sequence_value(stmt);
                            }
                            self.emit_unit_tail_result();
                            continue;
                        }
                        // The fragment that runs a parse-time `BEGIN` hands
                        // back its value (`Interpreter::run_parse_time_begin`).
                        Stmt::Phaser {
                            kind: PhaserKind::Begin,
                            body,
                            scope,
                            ..
                        } if self.parse_time_begin_unit
                            && !Self::is_var_trait_application(body) =>
                        {
                            self.compile_parse_time_begin_value(body, *scope);
                            self.emit_unit_tail_result();
                            continue;
                        }
                        Stmt::If {
                            cond,
                            then_branch,
                            else_branch,
                            binding_var,
                            is_statement_modifier,
                            ..
                        } => {
                            self.with_eval_container_tail(|c| {
                                c.compile_routine_tail_if(
                                    cond,
                                    then_branch,
                                    else_branch,
                                    binding_var,
                                    *is_statement_modifier,
                                );
                            });
                            self.emit_unit_tail_result();
                            continue;
                        }
                        Stmt::VarDecl { .. } => {
                            // VarDecl as last statement: compile normally, then
                            // load the declared variable back and set as topic
                            // so that implicit return works correctly.
                            let var_name =
                                crate::term_names::stmt_decl_storage_name(stmt).unwrap_or_default();
                            self.compile_stmt(stmt);
                            // The declaration compiled under its BEGIN-time
                            // resolved name (`our &infix:["\c[DOUBLE PLUS]"]`).
                            let var_name = if crate::adverb_name::needs_interp(&var_name) {
                                self.resolve_adverb_name(&var_name).unwrap_or(var_name)
                            } else {
                                var_name
                            };
                            if self.in_eval_unit && Self::is_plain_lexical_name(&var_name) {
                                self.with_eval_container_tail(|c| {
                                    c.emit_tail_var_stmt_value(stmt, &var_name, true);
                                });
                                self.emit_unit_tail_result();
                                continue;
                            }
                            let slot = self.alloc_local(&var_name);
                            self.code.emit(OpCode::GetLocal(slot));
                            self.emit_unit_tail_result();
                            continue;
                        }
                        // A statement-form I/O builtin tail prints and the unit's
                        // value is `True`, as for a routine body.
                        Stmt::Say(_)
                        | Stmt::Put(_)
                        | Stmt::Print(_)
                        | Stmt::Note(_)
                        | Stmt::Take(..)
                            if !self.unit_tail_sinks =>
                        {
                            self.compile_tail_builtin_value(stmt);
                            self.emit_unit_tail_result();
                            continue;
                        }
                        Stmt::ClassDecl { .. }
                        | Stmt::RoleDecl { .. }
                        | Stmt::SubsetDecl { .. } => {
                            self.compile_type_decl_value(stmt);
                            self.emit_unit_tail_result();
                            continue;
                        }
                        // A unit that ends in a `package` / `module` block is
                        // that package's type object, as a trailing `class`
                        // is.
                        Stmt::Package { .. } => {
                            self.compile_type_decl_value(stmt);
                            self.emit_unit_tail_result();
                            continue;
                        }
                        _ => {}
                    }
                }
                // `given`/`when`/`default` leave their block value on the stack
                // even in statement (sink) position — the tail-statement arms
                // above rely on that leaked value being the block result. That
                // of a *non-last* one is popped, or it would shadow the block's
                // real tail value (the stack top wins over the topic).
                self.unsunk_tail = self.block_ends_in_loop && i + 2 == stmts.len();
                self.compile_routine_stmt(stmt, is_last);
            }
        }
        self.close_succeed_taker(succeed_taker);
        self.record_unit_hidden_lexicals();
        // A routine of this unit that names lexicals by string (`sub e($c) { EVAL $c }`)
        // reads this unit's lexicals by name.
        self.bake_static_views_closing(0);
        self.note_routines_naming_lexicals();
        // ADR-19656: the unit's own scope settles the forward calls of its
        // routines.
        self.trir_forward_finish();
        self.code.compute_needs_env_sync();
        self.code.written_packages = self.written_packages(&self.code);
        // The statement after this one is another chunk: it reads the body's
        // variable from the env.
        if self.eval_our_beside_my {
            self.record_my_over_our();
        }
        if self.body_statement_unit {
            self.record_my_over_our();
            for (slot, name) in self.code.locals.iter().enumerate() {
                if name.starts_with(crate::term_names::TERM_PREFIX) {
                    self.code.needs_env_sync[slot] = true;
                }
            }
        }
        for slot in body_slots {
            self.code.needs_env_sync[slot as usize] = true;
            let name = Symbol::intern(&self.code.locals[slot as usize]);
            self.code.shadowed_body_lexicals.push(name);
        }
        self.take_compiled()
    }

    /// Compile the tail of a unit. That of an `EVAL` answers the container it
    /// names, as an `is rw` routine's does: `EVAL(q/$y/) = 5`.
    // Cost: O(1) plus `compile`.
    fn with_eval_container_tail(&mut self, compile: impl FnOnce(&mut Self)) {
        let rw_tail = self.rw_tail;
        self.rw_tail |= self.in_eval_unit && self.unit_tail_on_stack && !self.eval_answers_value;
        compile(self);
        self.rw_tail = rw_tail;
    }

    /// Dispose of a compilation unit's tail value: into `$_` (the
    /// mainline/EVAL result convention), or dropped when
    /// [`Compiler::unit_tail_discards`] is set.
    fn emit_unit_tail_result(&mut self) {
        if self.unit_tail_discards {
            self.code.emit(OpCode::Pop);
        } else if self.unit_tail_on_stack {
            // The value stays on the stack: `run_nested` returns it.
        } else {
            self.code.emit(OpCode::SetTopic);
        }
    }

    /// Compile a lexical block scope containing ENTER/LEAVE/KEEP/UNDO/PRE/POST
    /// phasers (`OpCode::BlockScope`). Shared by the top-level routine body,
    /// `Stmt::Block` statements, and `do`-block expressions so the phaser/value
    /// semantics (trailing ENTER as block value, `SetLine`-marker handling) stay
    /// in one place.
    ///
    /// `mode` selects how the block's trailing value is disposed of — see
    /// [`PhaserBlockResult`]. Do NOT use `ReturnViaTopic` for a same-frame
    /// statement context (a bare block statement, an `if`/`given` body): real
    /// Raku never sets `$_` from a block's own trailing statement value (`{
    /// 1; 2 }` does not make `$_` become `2`), and `SetTopic` there would
    /// clobber whatever `$_` the enclosing scope (e.g. a `given`'s
    /// topicalized value) already has live, since such a body shares the
    /// current frame's topic register rather than getting a fresh one. It is
    /// only safe for a routine's own compiled body, which always runs in its
    /// own fresh call frame (see `news/2026-08/given-if-block-scope-topic-clobber.md`).
    /// A plain `my $x;` / `my @a;` / `my %h;` with nothing but a name (and
    /// maybe a type): no initializer, binding, trait, `our`/`state` scope or
    /// `where` clause. Such a declaration only brings the variable into
    /// existence, so a block's `ENTER` phaser (which runs at block entry,
    /// before the statement itself) can already assign it, and the later
    /// declaration statement must not reset what the phaser stored
    /// (`{ my $f; ENTER { $f = 1 }; say $f }` prints 1).
    ///
    /// So is a `&name` constant whose value the parse fixed (`Expr::Literal`),
    /// which a slang's `statement` action merges into the scope: rakudo binds
    /// it before the block runs, so its `ENTER` phaser can call it (ADR-21813
    /// §2.3). Declaring it first runs nothing.
    // Cost: O(1).
    pub fn is_enter_hoistable_decl(stmt: &Stmt) -> bool {
        crate::ast::prefix_phaser_decls::is_enter_hoistable_decl(stmt)
    }

    pub(super) fn compile_phaser_block_scope(&mut self, stmts: &[Stmt], mode: PhaserBlockResult) {
        // A `CATCH` or `CONTROL` beside the phasers: its region is built first,
        // with this scope around it (`helpers_phaser_try`).
        if Self::has_catch_or_control(stmts) {
            self.next_phaser_scope_hoists = false;
            self.next_try_is_block = true;
            if matches!(mode, PhaserBlockResult::Push) {
                self.compile_implicit_try(stmts);
            } else {
                self.compile_implicit_try_sunk(stmts);
                self.code.emit(OpCode::Pop);
            }
            return;
        }
        self.compile_phaser_block_scope_inner(stmts, mode, None);
    }

    /// [`Self::compile_phaser_block_scope`] for a block whose routines no
    /// enclosing step hoisted: the scope declares them at its entry, so the
    /// whole block and its phasers see them.
    // Cost: O(n), n = size of the block.
    pub(super) fn compile_unhoisted_phaser_block(
        &mut self,
        stmts: &[Stmt],
        mode: PhaserBlockResult,
    ) {
        self.next_phaser_scope_hoists = true;
        self.compile_phaser_block_scope(stmts, mode);
    }

    /// [`Self::compile_unhoisted_phaser_block`] for a branch of an `if`: a
    /// scope of its own, so past the branch a name it declares is the
    /// enclosing variable again (`if 1 { my $x = 5; LEAVE ... }; $x`, #23440).
    // Cost: O(n), n = size of the branch.
    pub(super) fn compile_phaser_branch(&mut self, stmts: &[Stmt], mode: PhaserBlockResult) {
        let saved = self.push_dynamic_scope_lexical();
        self.compile_unhoisted_phaser_block(stmts, mode);
        self.pop_dynamic_scope_lexical(saved);
    }

    /// [`Self::compile_phaser_block_scope`], optionally compiling the body
    /// section as a `CATCH`/`CONTROL` region (see
    /// [`helpers_phaser_try::PhaserTryRegion`]).
    pub(in crate::compiler) fn compile_phaser_block_scope_inner(
        &mut self,
        stmts: &[Stmt],
        mode: PhaserBlockResult,
        try_region: Option<helpers_phaser_try::PhaserTryRegion>,
    ) {
        // Nobody takes the value: it is sunk before the exit phasers run. A
        // `let` asks for it, and is undone after a loop.
        let sunk = match mode {
            PhaserBlockResult::Discard if Self::has_real_let_deep(stmts) => {
                sunk_tail::body_after_loop(stmts)
            }
            PhaserBlockResult::Discard => sunk_tail::sunk_body(stmts),
            _ => None,
        };
        let stmts = sunk.as_deref().unwrap_or(stmts);
        // The block is a `:=` source (`$x := do { LEAVE ...; $s }`): its tail
        // hands out its container, and no other statement sees the flag.
        let rw_branch =
            std::mem::take(&mut self.rw_tail_branch) && matches!(mode, PhaserBlockResult::Push);
        let hoists = std::mem::take(&mut self.next_phaser_scope_hoists);
        let routine_body = std::mem::take(&mut self.next_phaser_scope_is_routine);
        let idx = self.code.emit(OpCode::BlockScope {
            pre_end: 0,
            enter_end: 0,
            body_end: 0,
            keep_start: 0,
            undo_start: 0,
            post_start: 0,
            end: 0,
            is_bare_block: false,
            decont_result: false,
            routine_body,
            asks_result: Self::has_keep_or_undo(stmts),
        });
        let entry_phaser = self.in_routine_entry_phaser;
        self.in_routine_entry_phaser |= routine_body;
        // The parameter of a pointy `given` is bound before any phaser of its
        // body runs (`given 2 -> $z { ENTER say $z }`).
        let parameter = stmts
            .first()
            .filter(|s| crate::ast::var_marks::binds_pointy_topic(s));
        if let Some(binding) = parameter {
            self.compile_stmt(binding);
        }
        Self::compile_pre_phasers(self, stmts);
        self.code.patch_block_pre_end(idx);
        // When the textually-last statement of the block is an ENTER phaser, its
        // entry-time value becomes the block's result value (Raku semantics).
        // Capture that value in the ENTER section via PushEnterResult and load it
        // back as the block result at the end of the body via LoadEnterResult.
        let last_idx = crate::ast::last_value_stmt_index(stmts, crate::ast::TailSkip::Markers)
            .unwrap_or(usize::MAX);
        let last_is_enter = matches!(
            stmts.get(last_idx),
            Some(Stmt::Phaser {
                kind: PhaserKind::Enter,
                ..
            })
        );
        // The block's plain declarations come into existence before its ENTER
        // phasers run (the phasers may assign them); see
        // `is_enter_hoistable_decl`.
        let has_enter = stmts.iter().any(|s| {
            matches!(
                s,
                Stmt::Phaser {
                    kind: PhaserKind::Enter,
                    ..
                }
            )
        });
        if has_enter {
            self.emit_enter_type_shells(stmts);
            for s in stmts.iter().filter(|s| Self::is_enter_hoistable_decl(s)) {
                self.compile_stmt(s);
            }
        }
        if hoists {
            self.hoist_sub_decls(stmts, true);
        }
        self.emit_first_phasers(stmts, false);
        for (i, s) in stmts.iter().enumerate() {
            if let Stmt::Phaser {
                kind: PhaserKind::Enter,
                body,
                bare,
                spans,
                ..
            } = s
            {
                // ADR-0048 Phase 2: `ENTER {}` does not take a signature in
                // raku. This function is the only place an ENTER body is
                // compiled (extracted from the enclosing block's statement
                // list before `compile_stmt` ever sees the wrapping
                // `Stmt::Phaser`), so the check lives here.
                if !bare && self.emit_block_placeholder_die(body) {
                    continue;
                }
                let at = Self::phaser_block_start(spans.as_deref());
                let body = &self.mark_phaser_state(body, *bare, false, at);
                if last_is_enter && i == last_idx {
                    self.compile_phaser_body_value(body, *bare);
                    self.code.emit(OpCode::PushEnterResult);
                } else {
                    self.compile_sunk_phaser_body(body, *bare);
                }
            }
        }
        self.code.patch_block_enter_end(idx);
        self.in_routine_entry_phaser = entry_phaser;
        let mut raw_tail = false;
        let body_stmts: Vec<&Stmt> = stmts
            .iter()
            .skip(usize::from(parameter.is_some()))
            .filter(|s| !(has_enter && Self::is_enter_hoistable_decl(s)))
            .filter(|s| {
                !matches!(
                    s,
                    Stmt::Phaser {
                        kind: PhaserKind::Enter
                            | PhaserKind::Leave
                            | PhaserKind::Keep
                            | PhaserKind::Undo
                            | PhaserKind::Pre
                            | PhaserKind::Post
                            | PhaserKind::First,
                        ..
                    }
                )
            })
            .collect();
        if let Some(region) = try_region {
            // The handler runs inside the scope, before its LEAVE phasers and
            // with its lexicals still live (rakudo's order).
            let nil_tail = stmts
                .get(last_idx)
                .is_some_and(crate::ast::is_nil_valued_tail_phaser);
            self.rw_tail_branch = rw_branch && !nil_tail;
            let judges_value = stmts.iter().any(|s| {
                matches!(
                    s,
                    Stmt::Phaser {
                        kind: PhaserKind::Keep | PhaserKind::Undo | PhaserKind::Post,
                        ..
                    }
                )
            });
            self.compile_phaser_scope_try_body(&body_stmts, region, nil_tail, judges_value);
        } else if last_is_enter {
            // The block result comes from the trailing ENTER phaser, so none of the
            // (earlier) non-phaser body statements provide the value; compile them
            // all in sink context and materialize the captured ENTER value.
            for s in body_stmts.iter() {
                self.compile_stmt_before_value(s);
            }
            self.code.emit(OpCode::LoadEnterResult);
            // `Discard` behaves like `Push` here (the value stays on the VM
            // stack through the LEAVE/KEEP/UNDO/POST sections below, so their
            // truthy/falsy KEEP-vs-UNDO check and any POST-phaser read of it
            // still see the real value) -- the trailing `Pop` that actually
            // discards it is emitted once, after those sections, at the very
            // end of this function.
            if matches!(mode, PhaserBlockResult::ReturnViaTopic) {
                self.code.emit(OpCode::SetTopic);
            }
        } else {
            // The value-producing statement is the last *non-marker* statement:
            // trailing `SetLine` markers (emitted between statements once real line
            // numbers differ) must not become the block's value, or a phaser-only
            // block would yield a spurious `True` and run KEEP instead of UNDO.
            // A trailing LEAVE/KEEP/UNDO/PRE/POST is the block's last statement
            // and makes its value Nil (`do { 42; LEAVE { } }` is Nil in rakudo).
            let last_value_idx = if stmts
                .get(last_idx)
                .is_some_and(crate::ast::is_nil_valued_tail_phaser)
            {
                None
            } else {
                crate::ast::last_value_stmt_index(&body_stmts, crate::ast::TailSkip::Markers)
            };
            for (i, s) in body_stmts.iter().enumerate() {
                if Some(i) == last_value_idx {
                    match mode {
                        // A block that yields its tail (`do { ...; $x }`, an
                        // EVAL'd unit) yields the tail's container, read after
                        // the LEAVE/KEEP/UNDO phasers ran: a phaser that
                        // changes `$x` changes the block's value (#17894). The
                        // container rides the stack through those sections and
                        // is decontainerized after them, at the end of this
                        // function.
                        PhaserBlockResult::Push
                            if let Some((name, slot)) = self.phaser_tail_scalar_slot(s) =>
                        {
                            // The slot is promoted to a shared cell, so a
                            // phaser's write lands in the container pushed here.
                            let name_idx = self.variable_name_constant(&name);
                            self.code.emit(OpCode::GetScalarContainer {
                                name_idx,
                                local_idx: Some(slot),
                            });
                            raw_tail = !rw_branch;
                        }
                        PhaserBlockResult::Push
                            if rw_branch
                                && matches!(s, Stmt::Expr(expr)
                                    if self.names_tail_container(expr)) =>
                        {
                            if let Stmt::Expr(expr) = s {
                                self.compile_tail_container(expr);
                            }
                        }
                        // `Discard` leaves the value on the stack too (see the
                        // trailing `Pop` at the end of this function) so the
                        // LEAVE/KEEP/UNDO/POST sections below can still see it.
                        PhaserBlockResult::Push | PhaserBlockResult::Discard => {
                            self.rw_tail_branch = rw_branch;
                            self.compile_last_stmt_as_value(s);
                            self.rw_tail_branch = false;
                        }
                        // A routine body's tail (ADR-0059: an `is rw` routine
                        // with LEAVE/ENTER phasers still returns its tail's
                        // container); every other tail shape is shared with
                        // the `let`/`do` block helper.
                        PhaserBlockResult::ReturnViaTopic => {
                            if let Stmt::Expr(expr) = s {
                                self.with_escape(true, |c| c.compile_routine_tail_expr(expr));
                                self.code.emit(OpCode::SetTopic);
                            } else {
                                self.compile_last_stmt_as_topic(s)
                            }
                        }
                    }
                } else {
                    // ADR-0052: a non-tail `given`/`when`/`default` statement
                    // nets one stack value; drop it so it cannot shadow the
                    // block's real tail value.
                    self.compile_stmt_discarding_value(s);
                }
            }
            // A phaser-only block (no value-producing statement) still needs a
            // value on the stack: for `Push`, the consumer needs one; for
            // `Discard`, the trailing `Pop` at the end of this function always
            // runs and needs something to pop.
            if matches!(mode, PhaserBlockResult::Push | PhaserBlockResult::Discard)
                && last_value_idx.is_none()
            {
                self.emit_nil_value();
            }
        }
        let region_scope = self.open_region_scope.take();
        self.record_block_scope_protected_slots(idx);
        self.code.patch_block_body_end(idx);
        self.code.patch_block_keep_start(idx);
        self.compile_exit_phasers(stmts, PhaserKind::Keep);
        self.code.patch_block_undo_start(idx);
        self.compile_exit_phasers(stmts, PhaserKind::Undo);
        self.code.patch_block_post_start(idx);
        Self::compile_post_phasers(self, stmts);
        if let Some(scope) = region_scope {
            self.pop_dynamic_scope_lexical(scope);
        }
        self.code.patch_loop_end(idx);
        // `Discard` kept the value on the stack through the sections above (so
        // KEEP/UNDO's truthy check and POST's topic read see the real value);
        // now that they have run, actually discard it.
        if matches!(mode, PhaserBlockResult::Discard) {
            self.code.emit(OpCode::Pop);
        }
        if raw_tail {
            self.code.emit(OpCode::DerefContainer);
        }
    }

    /// The local slot of a phaser block's tail statement when that tail is a
    /// plain `$` variable of this frame (`do { ...; $x }`), whose container the
    /// block hands on past its LEAVE phasers.
    // Cost: O(1).
    fn phaser_tail_scalar_slot(&self, stmt: &Stmt) -> Option<(String, u32)> {
        let Stmt::Expr(Expr::Var(name)) = stmt else {
            return None;
        };
        if name.starts_with(['@', '%', '&', '!', '.', '*', '?', '^', '~', '=']) || name == "_" {
            return None;
        }
        self.local_map.get(name).map(|&slot| (name.clone(), slot))
    }
}

/// Whether `pd` is a renamed named parameter (`:from($lang) is copy`) with a
/// trait that makes the variable of the new name writable.
// Cost: O(t), t = traits.
fn renamed_as_writable(pd: &crate::ast::ParamDef) -> bool {
    pd.named
        && pd
            .traits
            .iter()
            .any(|t| matches!(t.as_str(), "rw" | "raw" | "copy"))
}
