//! `EXPR.protect: { BODY }` with the block's code in place (ADR-15530).
//!
//! The block is the one block value `protect` calls, exactly once and before it
//! returns, so its code can stand where the call is, as `do { BODY }` does,
//! between taking the lock and giving it back (`OpCode::ProtectRegion`). The
//! ordinary call is compiled after it, for a receiver that is no plain lock.

use super::*;
use crate::ast_visit::{NameKind, Visit, contains_word, walk_expr, walk_stmt};

/// Routines and variables that can see that the block has no frame of its own.
const FRAME_NAMES: &[&str] = &[
    "EVAL",
    "EVALFILE",
    "evalbytes",
    "callframe",
    "callframes",
    "?BLOCK",
    "&?BLOCK",
];

/// Pseudo-packages, which name a scope by its distance from this one.
const FRAME_PREFIXES: &[&str] = &[
    "MY::",
    "OUTER::",
    "OUTERS::",
    "CALLER::",
    "CALLERS::",
    "LEXICAL::",
];

/// The body of the one bare block literal in `args`, when its code may run in
/// place (ADR-15530 D2). A block with placeholders is another node
/// (`Expr::AnonSubParams`).
// Cost: O(n), n = size of the block's AST.
pub(super) fn in_place_body(args: &[Expr]) -> Option<&[Stmt]> {
    let [
        Expr::AnonSub {
            body,
            is_block: true,
            is_rw: false,
            is_raw: false,
            ..
        },
    ] = args
    else {
        return None;
    };
    let mut scan = FrameUse::default();
    for stmt in body {
        scan.visit_stmt(stmt);
    }
    (!scan.found).then_some(body)
}

/// Whether a block uses what only a block called as a closure has.
#[derive(Default)]
struct FrameUse {
    found: bool,
    /// How many `gather`s inside the block enclose the node being visited.
    gathers: usize,
}

impl<'ast> Visit<'ast> for FrameUse {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found {
            return;
        }
        // A lazy pull suspends at the `take`, in the middle of the region.
        if matches!(stmt, Stmt::Take(..)) && self.gathers == 0 {
            self.found = true;
            return;
        }
        walk_stmt(self, stmt);
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.found {
            return;
        }
        match expr {
            Expr::PseudoStash(..)
            | Expr::SymbolicDeref { .. }
            | Expr::SymbolicDerefAssign { .. }
            | Expr::IndirectCodeLookup { .. } => self.found = true,
            Expr::Gather(..) => {
                self.gathers += 1;
                walk_expr(self, expr);
                self.gathers -= 1;
            }
            _ => walk_expr(self, expr),
        }
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        self.found |= match kind {
            // The block's own arguments (`@_`, `%_`).
            NameKind::ArrayVar | NameKind::HashVar if name == "_" => true,
            // `.take`, `take-rw`: as the statement above.
            _ if self.gathers == 0 && matches!(name, "take" | "take-rw") => true,
            NameKind::Source => FRAME_NAMES
                .iter()
                .chain(&["take", "take-rw"])
                .any(|word| contains_word(name, word)),
            _ => FRAME_NAMES.contains(&name),
        } || FRAME_PREFIXES.iter().any(|prefix| name.contains(prefix));
    }
}

impl Compiler {
    /// The expression whose value `stmt` only reads: a sunk one, and the right
    /// side of an assignment to a scalar, which copies the value out of its
    /// container.
    // Cost: O(1).
    pub(super) fn value_only_operand(stmt: &Stmt) -> Option<&Expr> {
        let scalar = |name: &str| !name.starts_with(['@', '%', '&']);
        match stmt {
            Stmt::Expr(expr) => Some(expr),
            Stmt::VarDecl {
                name,
                expr,
                marks,
                bind: None,
                constant: None,
                ..
            } if marks.term == crate::ast::var_marks::TermMark::No && scalar(name) => Some(expr),
            Stmt::Assign {
                name,
                expr,
                op: AssignOp::Assign,
                target_is_sigilless: false,
            } if scalar(name) => Some(expr),
            _ => None,
        }
    }

    /// Record that only the value of `expr` is used, not a container it may
    /// be; answers the previous record, to be put back into `value_only_expr`
    /// once `expr` is compiled. Code in place leaves a value where the block's
    /// call hands on a container (`$lock.protect({ $x })++`), so a region
    /// stands only where that makes no difference.
    // Cost: O(1).
    pub(super) fn note_value_only(&mut self, expr: Option<&Expr>) -> usize {
        let addr = expr.map_or(0, |e| std::ptr::from_ref(e) as usize);
        std::mem::replace(&mut self.value_only_expr, addr)
    }

    /// Whether [`Self::note_value_only`] recorded this very node.
    // Cost: O(1).
    pub(super) fn is_value_only(&self, expr: &Expr) -> bool {
        self.value_only_expr == std::ptr::from_ref(expr) as usize
    }

    /// Compile `call` = `target.protect(arg)`, whose block literal `arg` has
    /// the in-place body `body` ([`in_place_body`]).
    // Cost: O(n), n = size of the call's AST; the block is compiled twice.
    pub(super) fn compile_protect_region(
        &mut self,
        call: &Expr,
        target: &Expr,
        arg: &Expr,
        body: &[Stmt],
    ) {
        self.compile_expr(target);
        // A variable is read again by the ordinary call, which passes the
        // variable itself as the invocant; any other receiver is evaluated
        // once and stays on the stack.
        let keep_receiver = !matches!(target, Expr::Var(_));
        let region = self.code.emit(OpCode::ProtectRegion {
            body_end: 0,
            end: 0,
            keep_receiver,
        });
        self.compile_do_block_expr(body, &None, crate::ast::DoBlockOrigin::SourceBlock);
        self.code.patch_protect_region_body_end(region);
        let outer = std::mem::replace(&mut self.in_protect_fallback, true);
        if keep_receiver {
            self.compile_method_arg(arg);
            let name_idx = self.code.add_constant(Value::str_from("protect"));
            self.code.emit(OpCode::CallMethod {
                name_idx,
                arity: 1,
                modifier_idx: None,
                quoted: false,
                arg_sources_idx: None,
            });
        } else {
            self.compile_expr(call);
        }
        self.in_protect_fallback = outer;
        self.code.patch_protect_region_end(region);
    }
}
