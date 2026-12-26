//! Whether a finished top-level statement of the unit leaves an observable
//! effect to the unit's BEGIN-time prologue (ADR-0134), which runs after the
//! parse. A `BEGIN` the parser reaches after one cannot run at parse time
//! (ADR-17558 slice 5): it would run ahead of that effect, which rakudo runs
//! first. Code the prologue only declares (a routine, a class) is not such an
//! effect: a `BEGIN` that may run at parse time names none of it.

use crate::ast::{Expr, PhaserKind, Stmt};
use crate::ast_visit::{Visit, walk_expr, walk_stmt};

/// Whether `stmt` holds an effect the prologue runs: a `BEGIN` (statement or
/// value form, a `will begin` trait), a `constant` or `enum` value that is
/// computed, a user trait on a declaration (applied at BEGIN time), a dynamic
/// variable declaration, a `use`
/// the parse did not load (`use lib` included) other than an inert pragma, a
/// `need` or an `import`.
///
/// With `skip_begins`, statement-form `BEGIN`s do not count: a statement whose
/// nested `BEGIN` ran at parse time holds its replay there, and one that did
/// not set the unit's flag itself when the parser kept it (ADR-20166).
// Cost: O(n), n = size of `stmt`.
pub(super) fn has_prologue_effect(stmt: &Stmt, skip_begins: bool) -> bool {
    let mut finder = Finder {
        found: false,
        skip_begins,
        depth: 0,
    };
    finder.visit_stmt(stmt);
    finder.found
}

struct Finder {
    found: bool,
    skip_begins: bool,
    /// How many statements enclose the one being visited: 0 for the unit's
    /// top-level statement itself.
    depth: usize,
}

impl<'ast> Visit<'ast> for Finder {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found {
            return;
        }
        // A `BEGIN` a `Str.AST` unit already ran (ADR-18342 D3) left the
        // prologue nothing to run ahead of a later one.
        if matches!(stmt, Stmt::BeginRan { .. }) {
            return;
        }
        // Nor did a module's that ran at its parse (ADR-21056 A2): the
        // parse keeps its replay, which a later one starts from.
        if let Stmt::Phaser { body, .. } = stmt
            && matches!(
                body.as_slice(),
                [Stmt::BeginRanAtParse {
                    replay: Some(_),
                    ..
                }]
            )
        {
            return;
        }
        self.found = match stmt {
            // A `BEGIN` of bindings of literal containers is the replay of
            // one that ran at parse time (`Stmt::is_begin_bind_replay`).
            Stmt::Phaser {
                kind: PhaserKind::Begin,
                body,
                ..
            } => !self.skip_begins && !Stmt::is_begin_bind_replay(body),
            Stmt::Need { .. } | Stmt::Import { .. } => true,
            // An `augment` changes a package where the unit runs it; a
            // package composed at parse time after it would miss the change
            // (#20243), and a `BEGIN` after it would not see it.
            Stmt::AugmentClass { .. } => true,
            // `will begin` (the parser keeps the phasers beside the declaration).
            // One that ran at parse time left only the bindings of its
            // replay (`begin_at_parse::run_unit_will_begins`).
            Stmt::Ast(node) => matches!(
                node.as_ref(),
                crate::ast::parsed::ParsedStmt::WillDecl { phasers, .. }
                    if phasers.iter().any(|(kind, body)| {
                        *kind == PhaserKind::Begin && !Stmt::is_begin_bind_replay(body)
                    })
            ),
            // A dynamic variable the unit declares is in its frame, where a
            // prologue `BEGIN` finds it in its static state, as on rakudo. A
            // plain one is in the unit pad, where a parse-time `BEGIN` finds
            // it the same way (ADR-20414 B1).
            Stmt::VarDecl {
                name,
                constant,
                expr,
                custom_traits,
                ..
            } => {
                (constant.is_some()
                    && !matches!(expr, Expr::Literal(_) | Expr::Host(_))
                    && !matches!(expr, Expr::BareWord(word) if names_type(word))
                    && !matches!(expr, Expr::PhaserExpr { kind: PhaserKind::Begin, body } if is_replay(body)))
                    // An `is default(...)` of a literal on a scalar is the
                    // static state of its pad container (ADR-20414 B1).
                    || (!custom_traits.is_empty()
                        && super::begin_at_parse::defaulted_scalar_decl(stmt).is_none())
                    || (crate::parser::dynamic_var_key(name).is_some()
                        && (self.depth > 0
                            || super::begin_at_parse::plain_dynamic_var_decl_name(stmt).is_none()))
            }
            Stmt::EnumDecl {
                variants,
                custom_traits,
                ..
            } => {
                !custom_traits.is_empty()
                    || variants.iter().any(|(_, value)| {
                        value
                            .as_ref()
                            .is_some_and(|v| !matches!(v, Expr::Literal(_)))
                    })
            }
            Stmt::SubsetDecl { custom_traits, .. } => custom_traits
                .iter()
                .any(|(name, _)| !crate::ast::will_complain::is_entry(name)),
            // The installation order a candidate's parse stamped on it is no
            // trait the program wrote (`install_order::note_multi_installed`),
            // nor is an operator's precedence, which its registration only
            // attaches to the routine.
            Stmt::SubDecl { custom_traits, .. } => custom_traits.iter().any(|(name, _)| {
                !crate::compile_time_loader::is_parse_stamp_trait(name)
                    && name != crate::op_prec::PREC_TRAIT
            }),
            Stmt::TokenDecl { custom_traits, .. } | Stmt::RuleDecl { custom_traits, .. } => {
                custom_traits
                    .iter()
                    .any(|(name, _)| !name.starts_with("__"))
            }
            // `class C is flagged`: a lowercase parent no type answers to is
            // a trait for the unit's `trait_mod:<is>`.
            Stmt::ClassDecl {
                custom_traits,
                parents,
                does_parents,
                ..
            } => {
                !custom_traits.is_empty()
                    || parents.iter().any(|parent| {
                        parent.starts_with(|c: char| c.is_lowercase())
                            && !does_parents.contains(parent)
                            && !names_type(parent)
                    })
            }
            Stmt::Package { custom_traits, .. } => !custom_traits.is_empty(),
            // `role R is flagged` keeps the name among the body's statements.
            Stmt::RoleDecl {
                custom_traits,
                body,
                ..
            } => {
                !custom_traits.is_empty()
                    || body.iter().any(|member| {
                        matches!(member, Stmt::DoesDecl { name, from_is: true, .. }
                            if name.as_str().starts_with(|c: char| c.is_lowercase())
                                && !names_type(name.as_str()))
                    })
            }
            Stmt::HasDecl { unknown_traits, .. } => !unknown_traits.is_empty(),
            // A `use` the parse loaded has `site` set; its load already ran, in
            // source order. A `use lib` of paths the parse folds (a literal,
            // `$*PROGRAM.parent(2).add(...)`, `$?FILE.IO.parent.add(...)`)
            // was applied to the
            // parse's own search path when the parser reached it; the only
            // thing a later parse-time `BEGIN` could read of it is `$*REPO`,
            // which keeps such a `BEGIN` in the prologue
            // (`begin_body_core_names`).
            Stmt::Use {
                module, site, arg, ..
            } => {
                *site == 0
                    && !is_inert_pragma(module)
                    // A lexical pragma of an inner scope, which a `BEGIN` of
                    // that scope repeats ahead of its body (#20166).
                    && !(self.depth > 0 && crate::parser::scope_pragma::repeat_of(stmt).is_some())
                    && !(module == "lib"
                        && arg.as_ref().is_some_and(|arg| {
                            crate::parser::use_lib_args(arg)
                                .all(super::lib_paths::is_parse_time_lib_path)
                        }))
            }
            _ => false,
        };
        if !self.found {
            self.depth += 1;
            walk_stmt(self, stmt);
            self.depth -= 1;
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.found {
            return;
        }
        // A value-form `BEGIN` that ran at parse time left only its replay:
        // the bindings of the unit's variables it reached, then its value
        // (ADR-20414). That is no effect of its own.
        if let Expr::PhaserExpr {
            kind: PhaserKind::Begin,
            body,
        } = expr
            && (is_replay(body)
                // Nor did a module's that ran at its parse with an effect
                // the entry cannot record, which keeps its replay beside
                // the body (ADR-21056 A2).
                || matches!(
                    body.as_slice(),
                    [Stmt::BeginRanAtParse {
                        replay: Some(_),
                        ..
                    }]
                ))
        {
            return;
        }
        self.found = matches!(
            expr,
            Expr::PhaserExpr {
                kind: PhaserKind::Begin,
                ..
            }
        );
        if !self.found {
            walk_expr(self, expr);
        }
    }
}

/// Whether `body` is the replay a value-form `BEGIN` that ran at parse time
/// leaves (`begin_at_parse::run_unit_begin_value`): bindings of variables to
/// literal containers, then a literal value. No source spells a literal
/// container, so no `BEGIN` the program wrote has this shape.
// Cost: O(s), s = statements of `body`.
pub(super) fn is_replay(body: &[Stmt]) -> bool {
    let Some(Stmt::Expr(tail)) = body.last() else {
        return false;
    };
    let binds = |name: &str| {
        body.iter().any(|stmt| {
            matches!(stmt, Stmt::Assign { name: bound, expr: Expr::Literal(_) | Expr::Host(_), op: crate::ast::AssignOp::Bind, .. } if bound == name)
        })
    };
    // The value, or a variable the replay binds, whose container it hands out.
    let tail_ok = match tail {
        Expr::Literal(_) | Expr::Host(_) => true,
        Expr::Var(name) => binds(name),
        Expr::ArrayVar(name) => binds(&format!("@{name}")),
        Expr::HashVar(name) => binds(&format!("%{name}")),
        _ => false,
    };
    tail_ok
        && body[..body.len() - 1].iter().all(|stmt| {
            matches!(
                stmt,
                Stmt::Assign {
                    expr: Expr::Literal(_) | Expr::Host(_),
                    op: crate::ast::AssignOp::Bind,
                    ..
                }
            )
        })
}

/// A `use` whose prologue effect no `BEGIN` that may run at parse time can
/// observe: a pragma that only steers the parse or the
/// compiler (the ones the compiler compiles to nothing: `nqp`, `soft`,
/// `customtrait`, `oo`, `class`), and `Test`, whose load defines routines
/// and prints nothing.
// Cost: O(1).
fn is_inert_pragma(module: &str) -> bool {
    matches!(
        module,
        "Test"
            | "strict"
            | "experimental"
            | "isms"
            | "worries"
            | "precompilation"
            | "trace"
            | "MONKEY"
            | "MONKEY-SEE-NO-EVAL"
            | "MONKEY-TYPING"
            | "MONKEY-GUTS"
            | "MONKEY-BARS"
            | "MONKEY-SHINE"
            | "MONKEY-BRAINS"
            | "nqp"
            | "soft"
            | "customtrait"
            | "oo"
            | "class"
    )
}

/// Whether the bareword `word` names a type the parse knows: a core type, a
/// type the unit declared, or a package whose body is being parsed. A
/// constant initialized with one (`constant S = C`) is a type alias, which
/// the compiler resolves; the prologue runs nothing for it (#20617). Any
/// other bareword may be a call, which may have effects.
// Cost: O(k + d²), k = length of `word`, d = enclosing package depth.
fn names_type(word: &str) -> bool {
    crate::known_types::is_known_type_constraint(word)
        || super::is_user_declared_type(word)
        || super::parsing_packages()
            .iter()
            .any(|(short, full)| short == word || full == word)
}
