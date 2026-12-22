//! Whether a multi-parameter `for` loop (`for @a -> $k, $v { ... }`) can have
//! the VM bind its parameters straight into their slots
//! (`ForLoopSpec::multi_param_slot_base`).
//!
//! Without it, the loop hands each batch to a compiled bind prefix
//! (`build_for_bind_stmts`): a `.elems` method call for the arity check, an
//! index, a `my`-style declaration and a readonly mark per parameter, and the
//! driver's per-iteration readonly and cell bookkeeping for every name. That
//! was about 30k instructions per iteration of an empty two-parameter body,
//! ten times a one-parameter loop.
//!
//! The slot bind stores what the prefix's declaration stored (the element's
//! value, a `Proxy` fetched, itemized as a `$` store is) into a slot under the
//! parameter's own name, and marks the name readonly as the prefix did, so
//! every write form in the body checks the same mark. What the slot bind does
//! not do is keep the env binding the prefix's declaration kept, so the body
//! may not reach the parameter by name: no closure, routine or regex is
//! created in it, and no symbolic lookup is made. A run-time name lookup the
//! compiler cannot see (`EVAL`, `CALLER::`) is answered by mirroring the slot
//! into the env while one is possible (`reflective_name_access_possible`).
//!
//! An `@` parameter is bound to its element's list (`DeitemizeForBind`, as the
//! prefix binds it) in the same way, when the body only reads it: the whole
//! array as a call's argument, one element as an operand, or a method that
//! does not change it (`reads_array_param`). Every other use of an array
//! compiles to an op that names the variable, which has no env binding here.

use crate::ast::{AssignOp, Expr, ParamDef, Stmt};
use crate::ast_visit::{Visit, walk_expr, walk_stmt};
use crate::token_kind::TokenKind;

/// Whether every parameter of `-> params` is a plain required `$name` (or an
/// `@name` the body only reads) and
/// `body` cannot reach the parameters other than through their slots (see the
/// module docs). `params` are the loop's parameter names as the parser spells
/// them (`$k` is `"k"`), `params_def` their definitions.
// Cost: O(n + p^2), n = AST nodes of the body, p = parameters.
pub(super) fn multi_params_bind_in_slots(
    params: &[String],
    params_def: &[ParamDef],
    body: &[Stmt],
) -> bool {
    if params.len() < 2 || params.len() != params_def.len() {
        return false;
    }
    for (i, (name, def)) in params.iter().zip(params_def).enumerate() {
        if !plain_scalar_name(name.strip_prefix('@').unwrap_or(name))
            || !plain_def(def)
            || params[..i].contains(name)
        {
            return false;
        }
    }
    let mut scan = SlotBindScan { params, ok: true };
    for stmt in body {
        scan.visit_stmt(stmt);
        if !scan.ok {
            return false;
        }
    }
    true
}

/// A `$` parameter's bare name: an identifier, not the topic, unqualified.
// Cost: O(n), n = length of the name.
fn plain_scalar_name(name: &str) -> bool {
    name != "_"
        && name
            .chars()
            .next()
            .is_some_and(|c| c.is_alphabetic() || c == '_')
        && name
            .chars()
            .all(|c| c.is_alphanumeric() || c == '_' || c == '-' || c == '\'')
}

/// A required positional parameter with no type, trait, default, constraint
/// or destructuring.
// Cost: O(1).
fn plain_def(def: &ParamDef) -> bool {
    !def.named
        && !def.slurpy
        && !def.double_slurpy
        && !def.onearg
        && !def.sigilless
        && !def.optional_marker
        && !def.is_variadic()
        && def.default.is_none()
        && def.type_constraint.is_none()
        && def.type_capture.is_none()
        && def.literal_value.is_none()
        && def.sub_signature.is_none()
        && def.outer_sub_signature.is_none()
        && def.code_signature.is_none()
        && def.where_constraint.is_none()
        && def.shape_constraints.is_none()
        && def.traits.is_empty()
}

/// A method that reads its array invocant and hands out nothing that aliases
/// one of its element containers.
// Cost: O(1).
fn reads_array_param(method: &str) -> bool {
    matches!(
        method,
        "elems" | "end" | "sum" | "join" | "Str" | "gist" | "raku" | "Bool" | "Int" | "Numeric"
    )
}

/// Refuses a body that could reach a parameter other than through its slot.
struct SlotBindScan<'p> {
    params: &'p [String],
    ok: bool,
}

impl SlotBindScan<'_> {
    // Cost: O(p), p = parameters.
    fn names_param(&self, name: &str) -> bool {
        self.params.iter().any(|p| p == name)
    }

    /// Whether `expr` is one of the `@` parameters.
    // Cost: O(p), p = parameters.
    fn is_array_param(&self, expr: &Expr) -> bool {
        matches!(expr, Expr::ArrayVar(name)
            if self.params.iter().any(|p| p.strip_prefix('@') == Some(name.as_str())))
    }

    /// Visit a call's argument or an operator's operand, where an `@`
    /// parameter may stand whole.
    // Cost: O(n), n = AST nodes of `expr`.
    fn visit_operand(&mut self, expr: &Expr) {
        if !self.is_array_param(expr) {
            self.visit_expr(expr);
        }
    }
}

impl<'ast> Visit<'ast> for SlotBindScan<'_> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if !self.ok {
            return;
        }
        match stmt {
            // A `my` of a parameter's name shadows it with a slot of its own,
            // and a `:=` rebinds the parameter's slot.
            Stmt::VarDecl { name, .. } if self.names_param(name) => self.ok = false,
            Stmt::Assign { name, op, .. }
                if self.names_param(name)
                    && (matches!(op, AssignOp::Bind) || name.starts_with('@')) =>
            {
                self.ok = false
            }
            Stmt::VarDecl { .. }
            | Stmt::Assign { .. }
            | Stmt::Expr(_)
            | Stmt::Say(_)
            | Stmt::Put(_)
            | Stmt::Print(_)
            | Stmt::Note(_)
            | Stmt::Call { .. }
            | Stmt::If { .. }
            | Stmt::While { .. }
            | Stmt::Loop { .. }
            | Stmt::For { .. }
            | Stmt::Last(..)
            | Stmt::Next(..)
            | Stmt::Redo(..)
            | Stmt::Return(..)
            | Stmt::Die(..)
            | Stmt::Fail(..)
            | Stmt::MarkReadonly(..)
            | Stmt::LoopExitGuard { .. }
            | Stmt::LoopExitGuardEnd
            | Stmt::SetLine(..) => walk_stmt(self, stmt),
            _ => self.ok = false,
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if !self.ok {
            return;
        }
        match expr {
            Expr::AssignExpr { name, is_bind, .. }
                if self.names_param(name) && (*is_bind || name.starts_with('@')) =>
            {
                self.ok = false
            }
            Expr::MethodCall {
                target,
                name,
                args,
                modifier: None,
                ..
            } if self.is_array_param(target) && name.with_str(reads_array_param) => {
                for arg in args {
                    self.visit_operand(arg);
                }
            }
            Expr::MethodCall { target, args, .. } => {
                self.visit_expr(target);
                for arg in args {
                    self.visit_operand(arg);
                }
            }
            // A pair may hold its value's container.
            Expr::Binary {
                left, op, right, ..
            } if !matches!(op, TokenKind::FatArrow) => {
                for side in [left, right] {
                    match &**side {
                        Expr::Index { target, index, .. } if self.is_array_param(target) => {
                            self.visit_expr(index)
                        }
                        side => self.visit_expr(side),
                    }
                }
            }
            // Any other use of an `@` parameter.
            expr if self.is_array_param(expr) => self.ok = false,
            // Code created in the body captures by name; a regex can embed
            // code and interpolate by name; a symbolic lookup names a
            // variable at run time.
            Expr::Block { .. }
            | Expr::AnonSub { .. }
            | Expr::AnonSubParams { .. }
            | Expr::Lambda { .. }
            | Expr::WhateverCurry { .. }
            | Expr::Gather(..)
            | Expr::Once { .. }
            | Expr::Try { .. }
            | Expr::DoBlock { .. }
            | Expr::DoStmt(..)
            | Expr::PhaserExpr { .. }
            | Expr::BlockMagic
            | Expr::Feed { .. }
            | Expr::RegexLiteral { .. }
            | Expr::MatchRegex(..)
            | Expr::MatchRegexTree { .. }
            | Expr::MatchRegexDynamicAdverbs { .. }
            | Expr::Subst { .. }
            | Expr::NonDestructiveSubst { .. }
            | Expr::Transliterate { .. }
            | Expr::Ast(..)
            | Expr::SymbolicDeref { .. }
            | Expr::SymbolicDerefAssign { .. }
            | Expr::IndirectCodeLookup { .. }
            | Expr::IndirectSymbolBind { .. }
            | Expr::IndirectTypeLookup(..)
            | Expr::IndirectTypeLookupTail { .. }
            | Expr::IndirectTypeLookupAssign { .. }
            | Expr::PseudoStash { .. } => self.ok = false,
            _ => walk_expr(self, expr),
        }
    }
}
