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
//! and `&?BLOCK` is that one's. Only at the top of the unit does it get a
//! closure, as the unit's mainline and the body of a package have no code
//! object yet.

use crate::ast::{Expr, ParamDef, RoutineDeclarator, Stmt, is_chain_clause};
use crate::ast_visit::{VisitMut, walk_expr_mut, walk_stmt_mut, walk_stmts_mut};
use std::cell::Cell;

const NAME: &str = "?BLOCK";

thread_local! {
    /// Whether a tree made on this thread named `&?BLOCK`.
    static MENTIONED: Cell<bool> = const { Cell::new(false) };
}

/// Note that the tree being built names the code variable `name`.
// Cost: O(1).
pub(crate) fn note_code_var(name: &str) {
    if name == NAME {
        MENTIONED.with(|m| m.set(true));
    }
}

/// Give every block of `stmts` that runs in place and names `&?BLOCK` a
/// closure to answer with.
// Cost: O(1) while no tree of this thread named `&?BLOCK`, else O(n * d),
// n = AST nodes, d = depth of nested blocks that run in place.
pub(crate) fn lower_program(stmts: &mut Vec<Stmt>) {
    if MENTIONED.with(Cell::get) {
        let mut pass = Lower {
            frames: vec![Frame::Mainline],
            made: 0,
        };
        pass.visit_stmts_mut(stmts);
    }
}

/// What the innermost block around the node being visited answers with.
enum Frame {
    /// The top of the unit.
    Mainline,
    /// `&?BLOCK` is left as it is.
    HasOwn,
    /// A declared routine, which `&?ROUTINE` answers.
    Routine,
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

    /// `body`, a block that is a part of the block around it.
    // Cost: as `in_place`.
    fn part(&mut self, body: &mut Vec<Stmt>, param: Option<&str>) {
        if matches!(self.frames.last(), Some(Frame::Mainline)) {
            self.in_place(body, param);
        } else {
            self.visit_stmts_mut(body);
        }
    }

    /// `body`, a block that runs in place and binds the parameter `param`.
    // Cost: O(n), n = size of the body, plus its visit.
    fn in_place(&mut self, body: &mut Vec<Stmt>, param: Option<&str>) {
        let written = body.clone();
        self.frames.push(Frame::InPlace(None));
        self.visit_stmts_mut(body);
        let Some(Frame::InPlace(Some(name))) = self.frames.pop() else {
            return;
        };
        // A pointy block's parameters are declarations ahead of its body.
        let head = written.iter().take_while(|s| binds_parameter(s)).count();
        let mut params: Vec<String> = param.map(str::to_string).into_iter().collect();
        for stmt in &written[..head] {
            parameter_names(stmt, &mut params);
        }
        let closure = closure(params, written[head..].to_vec());
        body.insert(head, declaration(name, closure));
    }
}

/// The declaration a parameter of a pointy block became.
// Cost: O(k), k = declarations in the group.
fn binds_parameter(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::VarDecl { marks, .. } => marks.pointy_param || marks.restore_pointy_given_topic,
        crate::ast::sequence!(group) => group.iter().any(binds_parameter),
        _ => false,
    }
}

// Cost: O(k), k = declarations in the group.
fn parameter_names(stmt: &Stmt, names: &mut Vec<String>) {
    match stmt {
        Stmt::VarDecl { name, .. } => names.push(name.clone()),
        crate::ast::sequence!(group) => {
            for stmt in group {
                parameter_names(stmt, names);
            }
        }
        _ => {}
    }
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
            } => self.in_place(body, None),
            Stmt::If {
                cond,
                then_branch,
                else_branch,
                binding_var,
                is_statement_modifier: false,
                with_kind,
                ..
            } => {
                self.visit_expr_mut(cond);
                match then_branch.as_mut_slice() {
                    // `with X { BODY }` holds BODY in a `given`.
                    [Stmt::Given { topic, body, .. }] if with_kind.is_some() => {
                        self.visit_expr_mut(topic);
                        self.part(body, None);
                    }
                    // A hidden name binds the condition for a pointy `else`.
                    _ => {
                        let param = binding_var
                            .as_deref()
                            .filter(|name| !name.contains("__mutsu_"));
                        self.part(then_branch, param);
                    }
                }
                if is_chain_clause(else_branch) {
                    walk_stmts_mut(self, else_branch);
                } else {
                    self.part(else_branch, None);
                }
            }
            Stmt::Given {
                topic,
                body,
                is_statement_modifier: false,
                ..
            } => {
                self.visit_expr_mut(topic);
                self.in_place(body, None);
            }
            Stmt::While {
                cond,
                body,
                is_statement_modifier: false,
                ..
            } => {
                self.visit_expr_mut(cond);
                self.part(body, None);
            }
            Stmt::Loop {
                init,
                cond,
                step,
                body,
                ..
            } => {
                if let Some(init) = init {
                    self.visit_stmt_mut(init);
                }
                for expr in [cond, step].into_iter().flatten() {
                    self.visit_expr_mut(expr);
                }
                self.part(body, None);
            }
            Stmt::For { .. }
            | Stmt::TokenDecl { .. }
            | Stmt::RuleDecl { .. }
            | Stmt::ProtoToken { .. }
            | Stmt::ProtoDecl { .. }
            | Stmt::Package { .. }
            | Stmt::PackageRuntimeBody { .. }
            | Stmt::ClassDecl { .. }
            | Stmt::RoleDecl { .. }
            | Stmt::AugmentClass { .. }
            | Stmt::Whenever { .. } => self.within(Frame::HasOwn, |pass| walk_stmt_mut(pass, stmt)),
            _ => walk_stmt_mut(self, stmt),
        }
    }

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        match expr {
            Expr::CodeVar(name) if name == NAME => {
                let made = &mut self.made;
                match self.frames.last_mut() {
                    Some(Frame::Routine) => *name = "?ROUTINE".to_string(),
                    Some(Frame::InPlace(closure)) => {
                        *name = closure
                            .get_or_insert_with(|| {
                                *made += 1;
                                format!("__mutsu_inline_block_{made}")
                            })
                            .clone();
                    }
                    Some(Frame::Mainline | Frame::HasOwn) | None => {}
                }
            }
            Expr::Try { body, catch } => {
                self.in_place(body, None);
                if let Some(catch) = catch {
                    self.in_place(catch, None);
                }
            }
            // Their block runs in place, though it is written as an argument.
            Expr::Call { name, args, .. }
                if matches!(name.as_str(), "quietly" | "sink")
                    && matches!(args.as_slice(), [Expr::AnonSub { is_block: true, .. }]) =>
            {
                if let [Expr::AnonSub { body, .. }] = args.as_mut_slice() {
                    self.in_place(body, None);
                }
            }
            Expr::Gather(body)
            | Expr::Once { body, .. }
            | Expr::DoBlock {
                body,
                origin: crate::ast::DoBlockOrigin::SourceBlock,
                ..
            } => self.in_place(body, None),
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
