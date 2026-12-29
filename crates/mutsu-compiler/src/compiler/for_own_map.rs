//! A `for` whose source may be an object with a method `map` of its own
//! (#25109).
//!
//! In rakudo such a loop is a call of the source's `.map` when its value is
//! used, when it has a `FIRST`, `NEXT` or `LAST` phaser, or when its block
//! takes an optional or variadic parameter; any other loop walks the source's
//! iterator. mutsu runs the body in the frame of the loop, which does the same
//! unless the program declares the `map`. Only a unit that declares a method
//! of that name compiles the call as well: the body a second time, as a block,
//! behind a test of the source (`OpCode::HasOwnMethod`).

use super::Compiler;
use super::control_for::ForParts;
use crate::ast::{Expr, ForMode, ParamDef, PhaserKind, Stmt};
use crate::ast_visit::{Visit, walk_expr, walk_stmt};
use crate::opcode::OpCode;
use crate::value::Value;

/// How many bodies may be compiled as a block inside one another. Each level
/// adds a copy of what it encloses.
const MAX_DEPTH: u8 = 3;

/// How the test and the loop get at the source.
enum Source {
    /// It is read twice.
    Reread,
    /// It is evaluated once, into a sigilless variable.
    Bind,
}

// Cost: O(p), p = parentheses around `iterable`.
fn source_kind(iterable: &Expr, bound_scalar: impl Fn(&str) -> bool) -> Option<Source> {
    match iterable.peel_parens() {
        Expr::ZenSlice(inner) if matches!(inner.as_ref(), Expr::Var(_) | Expr::BareWord(_)) => {
            Some(Source::Reread)
        }
        Expr::ArrayVar(_) | Expr::HashVar(_) | Expr::BareWord(_) => Some(Source::Reread),
        // A `$` variable is an item, unless it was bound to its value.
        Expr::Var(name) if name == "self" || bound_scalar(name) => Some(Source::Reread),
        Expr::MethodCall { .. } | Expr::Call { .. } | Expr::ZenSlice(_) => Some(Source::Bind),
        _ => None,
    }
}

// Cost: O(1).
fn is_optional(def: &ParamDef) -> bool {
    def.is_variadic() || def.optional_marker || def.default.is_some()
}

// Cost: O(n), n = AST nodes of `body`.
fn has_iteration_phaser(body: &[Stmt]) -> bool {
    super::enter_phaser_exprs::stmts_have_first_expr(body)
        || body.iter().any(|stmt| {
            matches!(
                stmt,
                Stmt::Phaser {
                    kind: PhaserKind::First | PhaserKind::Next | PhaserKind::Last,
                    ..
                }
            )
        })
}

/// Finds a `next`, `last` or `redo` of the loop `label`.
struct LabelledExit<'l> {
    label: &'l str,
    found: bool,
}

impl<'ast> Visit<'ast> for LabelledExit<'_> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        self.found |= matches!(stmt,
            Stmt::Last(Some(label)) | Stmt::Next(Some(label)) | Stmt::Redo(Some(label))
                if label == self.label);
        walk_stmt(self, stmt);
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        self.found |= matches!(expr,
            Expr::ControlFlow { label: Some(label), .. } if label == self.label);
        walk_expr(self, expr);
    }
}

/// Whether `body` leaves its loop by the loop's label. The built-in `.map`
/// does not know the label it is given, so such a loop stays one.
// Cost: O(n), n = AST nodes of `body`; O(1) without a label.
fn leaves_by_label(label: Option<&str>, body: &[Stmt]) -> bool {
    label.is_some_and(|label| {
        let mut scan = LabelledExit {
            label,
            found: false,
        };
        for stmt in body {
            scan.visit_stmt(stmt);
        }
        scan.found
    })
}

impl Compiler {
    /// Whether [`Self::compile_for_or_own_map`] has to compile the loop.
    // Cost: O(1) in a unit without a method `map`; else O(n + p), n = the
    // body's AST nodes, p = parameters.
    pub(super) fn loop_may_call_own_map(&self, parts: &ForParts<'_>) -> bool {
        self.unit_writes.own_map
            && self.own_map_depth < MAX_DEPTH
            && matches!(parts.mode, ForMode::Normal)
            && !parts.explicit_zero_params
            && (parts.collect
                || has_iteration_phaser(parts.body)
                || parts
                    .param_def
                    .iter()
                    .chain(parts.params_def)
                    .any(is_optional))
            && match self.own_map_source(parts.iterable) {
                Some(Source::Reread) => true,
                // The elements of such a call belong to a variable.
                Some(Source::Bind) => Self::for_iterable_source_name(parts.iterable).is_none(),
                None => false,
            }
            && !leaves_by_label(parts.label.as_deref(), parts.body)
    }

    // Cost: O(p), p = parentheses around `iterable`.
    fn own_map_source(&self, iterable: &Expr) -> Option<Source> {
        source_kind(iterable, |name| self.unit_writes.bound.contains(name))
    }

    /// Compile a loop as a call of its source's own `.map`, or else as `ordinary`
    /// compiles it.
    // Cost: that of the body, plus that of `ordinary`.
    pub(super) fn compile_for_or_own_map(
        &mut self,
        parts: ForParts<'_>,
        ordinary: impl FnOnce(&mut Self, ForParts<'_>),
    ) {
        let bound;
        let parts = if matches!(self.own_map_source(parts.iterable), Some(Source::Bind)) {
            bound = self.bind_hidden_term("own-map-src", parts.iterable);
            ForParts {
                iterable: &bound,
                ..parts
            }
        } else {
            parts
        };
        let block = Self::loop_block(&parts);
        let mut args = vec![block];
        if let Some(label) = parts.label {
            args.push(Expr::Binary {
                left: Box::new(Expr::Literal(crate::ast::Literal::from(Value::str(
                    "label".to_string(),
                )))),
                op: crate::token_kind::TokenKind::FatArrow,
                right: Box::new(Self::loop_label(label)),
                form: crate::ast::BinaryForm::Infix,
            });
        }
        let call = Expr::MethodCall {
            target: Box::new(parts.iterable.clone()),
            name: crate::sym!("map"),
            args,
            modifier: None,
            quoted: false,
            sugar: false,
        };
        self.compile_expr(parts.iterable);
        let name_idx = self.code.add_constant(Value::str("map".to_string()));
        self.code.emit(OpCode::HasOwnMethod(name_idx));
        let to_loop = self.code.emit(OpCode::JumpIfFalse(0));
        self.code.emit(OpCode::Pop);
        self.own_map_depth += 1;
        if parts.collect {
            self.compile_expr(&Expr::MethodCall {
                target: Box::new(call),
                name: crate::sym!("eager"),
                args: Vec::new(),
                modifier: None,
                quoted: false,
                sugar: false,
            });
        } else {
            // What the method answers runs, unused.
            self.compile_stmt(&Stmt::Expr(Expr::MethodCall {
                target: Box::new(call),
                name: crate::sym!("sink"),
                args: Vec::new(),
                modifier: None,
                quoted: false,
                sugar: false,
            }));
        }
        self.own_map_depth -= 1;
        let to_end = self.code.emit(OpCode::Jump(0));
        self.code.patch_jump(to_loop);
        self.code.emit(OpCode::Pop);
        ordinary(self, parts);
        self.code.patch_jump(to_end);
    }

    /// The value of the label `name` of a loop. The parser knows its place in
    /// the source and this does not, so `.gist` shows the name only.
    // Cost: O(n), n = length of the name and of the file's path.
    fn loop_label(name: &str) -> Expr {
        let file = crate::unit_source_file::current()
            .map_or_else(|| "<unknown>".to_string(), |file| file.resolve());
        let label = crate::value::label::make_label(name, &file, 0, "", "");
        Expr::Literal(crate::ast::Literal::from(label))
    }

    /// The block of the loop `parts` as an argument.
    // Cost: O(n), n = AST nodes of the body.
    fn loop_block(parts: &ForParts<'_>) -> Expr {
        let (params, param_defs) = if parts.params.is_empty() {
            (
                parts.param.iter().cloned().collect::<Vec<_>>(),
                parts.param_def.iter().cloned().collect::<Vec<_>>(),
            )
        } else {
            (parts.params.to_vec(), parts.params_def.to_vec())
        };
        if params.is_empty() {
            return Expr::AnonSub {
                body: parts.body.to_vec(),
                is_rw: parts.rw_block,
                is_raw: false,
                is_block: true,
                doc: Default::default(),
            };
        }
        Expr::AnonSubParams {
            params,
            param_defs,
            return_type: crate::ast::block_return::declared(parts.body).map(str::to_string),
            body: parts.body.to_vec(),
            is_rw: parts.rw_block,
            is_raw: false,
            custom_traits: Default::default(),
            is_whatever_code: false,
            declarator: crate::ast::RoutineDeclarator::Block,
        }
    }
}
