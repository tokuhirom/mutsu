//! `&?BLOCK` in a block that runs in place.
//!
//! A bare block, the body of `given`, `do` or `try`, a phaser and so on run
//! without a code object of their own, so nothing answers `&?BLOCK` in them.
//! This pass gives such a block one where the program asks for it:
//!
//! ```raku
//! { say $n; &?BLOCK() if $n++ < 3 }
//! # becomes
//! { my &B = { say $n; &?BLOCK() if $n++ < 3 }; say $n; B() if $n++ < 3 }
//! ```
//!
//! In the closure `&?BLOCK` is the closure itself. The body of a `for` is left
//! alone: the loop makes its own block value (`Stmt::For::uses_block_magic`).
//! Directly in a declared sub or method, `&?BLOCK` is `&?ROUTINE`.
//!
//! The block of an `if`, `unless`, `with`, `while`, `until`, `loop` or
//! `repeat` is no such block: rakudo runs it as a part of the block around it,
//! and `&?BLOCK` is that one's.
//!
//! The mainline of a unit, the body of a package and a code block in a regex
//! run in place too. The closure of the first two leaves out what declares a
//! type, a method or an import: that happened once, and a call of the block
//! runs its statements. The mainline's block is named `<unit>`.
//!
//! The default of an attribute is a method without a name to rakudo, which
//! both `&?BLOCK` and `&?ROUTINE` name there.

use crate::ast::{Expr, Literal, ParamDef, RoutineDeclarator, Stmt, is_chain_clause};
use crate::ast_visit::{
    VisitMut, walk_expr_mut, walk_regex_node_mut, walk_stmt_mut, walk_stmts_mut,
};
use crate::regex_tree::RegexNode;
use std::cell::Cell;

const NAME: &str = "?BLOCK";
const ROUTINE: &str = "?ROUTINE";

/// What the name of a closure this pass makes starts with.
const CLOSURE: &str = "__mutsu_inline_block_";

thread_local! {
    /// Whether a tree made on this thread named `&?BLOCK` or `&?ROUTINE`.
    static MENTIONED: Cell<bool> = const { Cell::new(false) };
}

/// Note that the tree being built names the code variable `name`.
// Cost: O(1).
pub(crate) fn note_code_var(name: &str) {
    if name == NAME || name == ROUTINE {
        MENTIONED.with(|m| m.set(true));
    }
}

/// Give every block of `stmts` that runs in place and names `&?BLOCK` a
/// closure to answer with.
// Cost: O(1) while no tree of this thread named one of the two, else O(n * d),
// n = AST nodes, d = depth of nested blocks that run in place.
pub(crate) fn lower_program(stmts: &mut Vec<Stmt>) {
    if MENTIONED.with(Cell::get) {
        let mut pass = Lower {
            frames: Vec::new(),
            made: 0,
        };
        let unit = !matches!(
            stmts.iter().find(|stmt| !matches!(stmt, Stmt::SetLine(..))),
            Some(Stmt::Package { is_unit: true, .. })
        );
        if let Some((at, name)) = pass.in_place(stmts, is_declaration)
            && unit
        {
            stmts.insert(at + 1, named(&name, "<unit>"));
        }
    }
}

/// `&closure.set_name(NAME)`.
// Cost: O(1).
fn named(closure: &str, name: &str) -> Stmt {
    Stmt::Expr(Expr::MethodCall {
        target: Box::new(Expr::CodeVar(closure.to_string())),
        name: crate::symbol::Symbol::intern("set_name"),
        args: vec![Expr::Literal(Literal::str(name.to_string()))],
        modifier: None,
        quoted: false,
        sugar: false,
    })
}

/// What the innermost block around the node being visited answers with.
enum Frame {
    /// `&?BLOCK` is left as it is.
    HasOwn,
    /// A declared routine, which `&?ROUTINE` answers.
    Routine,
    /// The default of an attribute, `written` this way: a method.
    Default { written: Expr },
    /// The block runs in place; the closure's name once it is asked for.
    InPlace(Option<String>),
}

struct Lower {
    frames: Vec<Frame>,
    /// How many closures were named.
    made: usize,
}

impl Lower {
    fn within(&mut self, frame: Frame, walk: impl FnOnce(&mut Self)) {
        self.frames.push(frame);
        walk(self);
        self.frames.pop();
    }

    /// `body`, a block that runs in place.
    // Cost: as `in_place`.
    fn block(&mut self, body: &mut Vec<Stmt>) {
        let _ = self.in_place(body, runs_once);
    }

    /// `body`, the body of a package.
    // Cost: as `in_place`.
    fn package(&mut self, body: &mut Vec<Stmt>) {
        let _ = self.in_place(body, is_declaration);
    }

    /// `body`, statements that run in place. Their closure has no statement
    /// that `left_out` names. Answers where the closure is declared, and its
    /// name.
    // Cost: O(n), n = size of the body, plus its visit.
    fn in_place(
        &mut self,
        body: &mut Vec<Stmt>,
        left_out: fn(&Stmt) -> bool,
    ) -> Option<(usize, String)> {
        let written = body.clone();
        self.frames.push(Frame::InPlace(None));
        self.visit_stmts_mut(body);
        let Some(Frame::InPlace(Some(name))) = self.frames.pop() else {
            return None;
        };
        // A pointy block's parameters are declarations ahead of its body.
        let head = written
            .iter()
            .take_while(|stmt| parameter_names(stmt).next().is_some())
            .count();
        let params = written[..head]
            .iter()
            .flat_map(parameter_names)
            .cloned()
            .collect();
        let mut again = written[head..].to_vec();
        again.retain(|stmt| !left_out(stmt));
        let closure = closure(params, again);
        body.insert(head, declaration(name.clone(), closure));
        Some((head, name))
    }
}

/// Whether `stmt` declares a closure of this pass, which repeats statements
/// around it.
// Cost: O(1).
pub(super) fn is_copy(stmt: &Stmt) -> bool {
    matches!(stmt, Stmt::VarDecl { name, .. }
        if name.strip_prefix('&').is_some_and(|name| name.starts_with(CLOSURE)))
}

/// Whether `stmt` is a phaser that runs once for the program, whatever block
/// it is in.
// Cost: O(1).
fn runs_once(stmt: &Stmt) -> bool {
    use crate::ast::PhaserKind::{Begin, Check, End, Init};
    matches!(
        stmt,
        Stmt::Phaser {
            kind: Begin | Check | Init | End,
            ..
        }
    )
}

/// Whether `stmt` declares or imports something that a second run of the
/// mainline or of a package's body does not declare again.
// Cost: O(1).
fn is_declaration(stmt: &Stmt) -> bool {
    runs_once(stmt)
        || matches!(
            stmt,
            Stmt::SubDecl { .. }
                | Stmt::MethodDecl { .. }
                | Stmt::ProtoDecl { .. }
                | Stmt::TokenDecl { .. }
                | Stmt::RuleDecl { .. }
                | Stmt::ProtoToken { .. }
                | Stmt::Package { .. }
                | Stmt::PackageRuntimeBody { .. }
                | Stmt::PackageHeaderGroup(..)
                | Stmt::ClassDecl { .. }
                | Stmt::RoleDecl { .. }
                | Stmt::AugmentClass { .. }
                | Stmt::EnumDecl { .. }
                | Stmt::SubsetDecl { .. }
                | Stmt::HasDecl { .. }
                | Stmt::AttributeDeclGroup(..)
                | Stmt::DoesDecl { .. }
                | Stmt::TrustsDecl { .. }
                | Stmt::LanguageVersion { .. }
                | Stmt::Use { .. }
                | Stmt::No { .. }
                | Stmt::Need { .. }
                | Stmt::Import { .. }
        )
}

/// The names of the pointy block's parameters `stmt` declares: it is such a
/// declaration, or a group that holds some.
// Cost: O(k), k = statements in the group.
fn parameter_names(stmt: &Stmt) -> impl Iterator<Item = &String> {
    let group = match stmt {
        crate::ast::sequence!(group) => group.as_slice(),
        single => std::slice::from_ref(single),
    };
    group.iter().filter_map(|stmt| match stmt {
        Stmt::VarDecl { name, marks, .. }
            if marks.pointy_param || marks.restore_pointy_given_topic =>
        {
            Some(name)
        }
        _ => None,
    })
}

// Cost: O(p), p = parameters.
fn closure(params: Vec<String>, body: Vec<Stmt>) -> Expr {
    if params.is_empty() {
        return Expr::AnonSub {
            body,
            is_rw: false,
            is_raw: false,
            is_block: true,
            doc: Default::default(),
        };
    }
    Expr::AnonSubParams {
        param_defs: params.iter().cloned().map(ParamDef::blank).collect(),
        params,
        return_type: None,
        body,
        is_rw: false,
        is_raw: false,
        custom_traits: Default::default(),
        is_whatever_code: false,
        declarator: RoutineDeclarator::Block,
    }
}

/// `method { DEFAULT }`, the default of an attribute as a method. Its
/// `&?BLOCK` is itself.
// Cost: O(n), n = size of `written`.
fn default_method(written: &Expr) -> Expr {
    let mut body = Stmt::Expr(written.clone());
    let mut inside = Lower {
        frames: vec![Frame::Routine],
        made: 0,
    };
    walk_stmt_mut(&mut inside, &mut body);
    let invocant = ParamDef {
        is_invocant: true,
        implicit_invocant: true,
        ..ParamDef::blank("self".to_string())
    };
    let topic = ParamDef {
        type_constraint: Some("Mu".to_string()),
        ..ParamDef::blank("_".to_string())
    };
    let named = ParamDef {
        slurpy: true,
        ..ParamDef::blank("%_".to_string())
    };
    Expr::AnonSubParams {
        params: ["self", "_", "%_"].map(str::to_string).to_vec(),
        param_defs: vec![invocant, topic, named],
        return_type: None,
        body: vec![body],
        is_rw: false,
        is_raw: false,
        custom_traits: Default::default(),
        is_whatever_code: false,
        declarator: RoutineDeclarator::Method,
    }
}

/// `my &NAME = EXPR`.
// Cost: O(1).
fn declaration(name: String, expr: Expr) -> Stmt {
    Stmt::VarDecl {
        marks: Default::default(),
        anonymous: false,
        name: format!("&{name}"),
        expr,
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
    }
}

impl VisitMut for Lower {
    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        match stmt {
            Stmt::SubDecl { .. } | Stmt::MethodDecl { .. } => {
                self.within(Frame::Routine, |pass| walk_stmt_mut(pass, stmt))
            }
            // `while COND -> $x { }`: the parameter is declared around the loop.
            Stmt::Block(body) if matches!(body.first(), Some(Stmt::VarDecl { marks, .. }) if marks.loop_param) => {
                self.visit_stmts_mut(body)
            }
            Stmt::Block(body)
            | Stmt::Phaser {
                body, bare: false, ..
            }
            | Stmt::Catch(body)
            | Stmt::Control(body)
            | Stmt::React {
                body,
                blorst: false,
            } => self.block(body),
            Stmt::If {
                cond,
                then_branch,
                else_branch,
                is_statement_modifier: false,
                with_kind,
                ..
            } => {
                self.visit_expr_mut(cond);
                match then_branch.as_mut_slice() {
                    // `with X { BODY }` holds BODY in a `given`.
                    [Stmt::Given { topic, body, .. }] if with_kind.is_some() => {
                        self.visit_expr_mut(topic);
                        self.visit_stmts_mut(body);
                    }
                    _ => self.visit_stmts_mut(then_branch),
                }
                if is_chain_clause(else_branch) {
                    walk_stmts_mut(self, else_branch);
                } else {
                    self.visit_stmts_mut(else_branch);
                }
            }
            Stmt::Given {
                topic,
                body,
                is_statement_modifier: false,
                ..
            } => {
                self.visit_expr_mut(topic);
                self.block(body);
            }
            Stmt::While {
                cond,
                body,
                is_statement_modifier: false,
                ..
            } => {
                self.visit_expr_mut(cond);
                self.visit_stmts_mut(body);
            }
            Stmt::Loop {
                init,
                cond,
                step,
                body,
                ..
            } => {
                if let Some(init) = init {
                    walk_stmt_mut(self, init);
                }
                for expr in [cond, step].into_iter().flatten() {
                    self.visit_expr_mut(expr);
                }
                self.visit_stmts_mut(body);
            }
            Stmt::For { .. }
            | Stmt::TokenDecl { .. }
            | Stmt::RuleDecl { .. }
            | Stmt::ProtoToken { .. }
            | Stmt::ProtoDecl { .. }
            | Stmt::Whenever { .. } => self.within(Frame::HasOwn, |pass| walk_stmt_mut(pass, stmt)),
            Stmt::HasDecl {
                default,
                default_is_trait,
                ..
            } => {
                let frame = match default {
                    Some(written) if !*default_is_trait => Frame::Default {
                        written: written.clone(),
                    },
                    _ => Frame::HasOwn,
                };
                self.within(frame, |pass| walk_stmt_mut(pass, stmt))
            }
            Stmt::Package { body, .. }
            | Stmt::PackageRuntimeBody { body, .. }
            | Stmt::ClassDecl { body, .. }
            | Stmt::RoleDecl { body, .. }
            | Stmt::AugmentClass { body, .. } => {
                let mut own = std::mem::take(body);
                self.package(&mut own);
                self.within(Frame::HasOwn, |pass| walk_stmt_mut(pass, stmt));
                if let Stmt::Package { body, .. }
                | Stmt::PackageRuntimeBody { body, .. }
                | Stmt::ClassDecl { body, .. }
                | Stmt::RoleDecl { body, .. }
                | Stmt::AugmentClass { body, .. } = stmt
                {
                    *body = own;
                }
            }
            _ => walk_stmt_mut(self, stmt),
        }
    }

    fn visit_regex_node_mut(&mut self, node: &mut RegexNode) {
        match node {
            RegexNode::CodeAssertion { body, .. }
            | RegexNode::CodeBlock { body, .. }
            | RegexNode::InterpolatedBlock { body, .. } => self.block(body),
            _ => walk_regex_node_mut(self, node),
        }
    }

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        if let Expr::CodeVar(name) = expr
            && (name == NAME || name == ROUTINE)
            && let Some(Frame::Default { written }) = self.frames.last()
        {
            *expr = default_method(written);
            return;
        }
        match expr {
            Expr::CodeVar(name) if name == NAME => {
                let made = &mut self.made;
                match self.frames.last_mut() {
                    Some(Frame::Routine) => *name = ROUTINE.to_string(),
                    Some(Frame::InPlace(closure)) => {
                        *name = closure
                            .get_or_insert_with(|| {
                                *made += 1;
                                format!("{CLOSURE}{made}")
                            })
                            .clone();
                    }
                    Some(Frame::HasOwn | Frame::Default { .. }) | None => {}
                }
            }
            Expr::Try { body, catch } => {
                self.block(body);
                if let Some(catch) = catch {
                    self.block(catch);
                }
            }
            // Their block runs in place, though it is written as an argument.
            Expr::Call { name, args, .. }
                if matches!(name.as_str(), "quietly" | "sink")
                    && matches!(args.as_slice(), [Expr::AnonSub { is_block: true, .. }]) =>
            {
                if let [Expr::AnonSub { body, .. }] = args.as_mut_slice() {
                    self.block(body);
                }
            }
            Expr::Gather(body)
            | Expr::Once { body, .. }
            | Expr::DoBlock {
                body,
                origin: crate::ast::DoBlockOrigin::SourceBlock,
                ..
            } => self.block(body),
            Expr::Block(..)
            | Expr::AnonSub { .. }
            | Expr::AnonSubParams { .. }
            | Expr::Lambda { .. }
            | Expr::PhaserExpr { .. } => {
                self.within(Frame::HasOwn, |pass| walk_expr_mut(pass, expr))
            }
            _ => walk_expr_mut(self, expr),
        }
    }
}
