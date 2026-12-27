//! `Block.phasers` and `Block.callable_for_phaser` (#15375).
//!
//! Rakudo keeps a block's loop and scope phasers in a table keyed by the
//! phaser's name; the parallel-iteration modules (ParaSeq) pull the `FIRST`,
//! `NEXT` and `LAST` callables out of a block they run themselves. mutsu keeps
//! a phaser as a top-level `Stmt::Phaser` of the block's body, so both methods
//! read it from there and answer a fresh `Block` that runs the phaser body in
//! the block's captured scope.

use super::*;
use crate::ast::{PhaserKind, Stmt};

/// The phaser kind a block keeps a table entry for, spelled as rakudo's
/// `phasers` key (`"NEXT"`); `None` for any other name, including the
/// compile-time phasers (`BEGIN`, `CHECK`, `INIT`, `END`), which a block does
/// not carry.
// Cost: O(1).
fn block_phaser_kind(name: &str) -> Option<PhaserKind> {
    let kind = match name {
        "ENTER" => PhaserKind::Enter,
        "LEAVE" => PhaserKind::Leave,
        "KEEP" => PhaserKind::Keep,
        "UNDO" => PhaserKind::Undo,
        "FIRST" => PhaserKind::First,
        "NEXT" => PhaserKind::Next,
        "LAST" => PhaserKind::Last,
        "PRE" => PhaserKind::Pre,
        "POST" => PhaserKind::Post,
        "QUIT" => PhaserKind::Quit,
        "CLOSE" => PhaserKind::Close,
        _ => return None,
    };
    Some(kind)
}

/// Whether `kind` is one a block keeps in its phaser table (the compile-time
/// phasers `BEGIN`, `CHECK`, `INIT`, `END` are not).
// Cost: O(1).
fn block_phaser_kind_known(kind: &PhaserKind) -> bool {
    matches!(
        kind,
        PhaserKind::Enter
            | PhaserKind::Leave
            | PhaserKind::Keep
            | PhaserKind::Undo
            | PhaserKind::First
            | PhaserKind::Next
            | PhaserKind::Last
            | PhaserKind::Pre
            | PhaserKind::Post
            | PhaserKind::Quit
            | PhaserKind::Close
    )
}

/// Whether rakudo appends a phaser of `kind` to its table entry (`ENTER`,
/// `FIRST`, `PRE` run in declaration order) rather than prepending it (the
/// rest run last-declared first).
// Cost: O(1).
fn runs_in_declaration_order(kind: &PhaserKind) -> bool {
    matches!(kind, PhaserKind::Enter | PhaserKind::First | PhaserKind::Pre)
}

impl Interpreter {


    /// The `name` phasers of the block `data`, in the order rakudo runs them;
    /// empty for a name that is not a block phaser.
    // Cost: O(s) over the block's s top-level statements.
    pub(crate) fn block_phasers(data: &crate::value::SubData, name: &str) -> Vec<Value> {
        let Some(kind) = block_phaser_kind(name) else {
            return Vec::new();
        };
        let mut found: Vec<Value> = data
            .body
            .iter()
            .filter_map(|stmt| match stmt {
                Stmt::Phaser {
                    kind: stmt_kind,
                    body,
                    ..
                } if *stmt_kind == kind => Some(phaser_block(data, answered_body(&kind, body.clone()))),
                _ => None,
            })
            .collect();
        if !runs_in_declaration_order(&kind) {
            found.reverse();
        }
        found
    }

    /// `Block.has-phaser`: whether the block carries a `name` phaser; `False` for
    /// a name that is not a block phaser. `name = None` asks for any phaser
    /// (`Block.has-phasers`). Rakudo also answers `LEAVE` for a block whose loop
    /// or `KEEP`/`PRE`/`POST` phasers it wraps in one; that is an internal
    /// detail of its phaser table and is not reproduced.
    // Cost: O(s) over the block's s top-level statements.
    pub(crate) fn block_has_phaser(data: &crate::value::SubData, name: Option<&str>) -> bool {
        let wanted = match name {
            Some(name) => match block_phaser_kind(name) {
                Some(kind) => Some(kind),
                None => return false,
            },
            None => None,
        };
        data.body.iter().any(|stmt| match stmt {
            Stmt::Phaser { kind, .. } => {
                block_phaser_kind_known(kind) && wanted.as_ref().is_none_or(|w| w == kind)
            }
            _ => false,
        })
    }

    /// `Block.fire_phasers`: run every `name` phaser of the block, in order.
    // Cost: O(s) over the block's s top-level statements, plus the phasers'.
    pub(crate) fn fire_block_phasers(
        &mut self,
        data: &crate::value::SubData,
        name: &str,
    ) -> Result<Value, RuntimeError> {
        for phaser in Self::block_phasers(data, name) {
            self.call_sub_value(phaser, Vec::new())?;
        }
        Ok(Value::NIL)
    }

    /// `Block.callable_for_phaser`: the block that runs every `name` phaser in
    /// order, or `Nil` when the block has none.
    // Cost: O(s) over the block's s top-level statements.
    pub(crate) fn block_callable_for_phaser(data: &crate::value::SubData, name: &str) -> Value {
        let Some(kind) = block_phaser_kind(name) else {
            return Value::NIL;
        };
        let mut bodies: Vec<Vec<Stmt>> = data
            .body
            .iter()
            .filter_map(|stmt| match stmt {
                Stmt::Phaser {
                    kind: stmt_kind,
                    body,
                    ..
                } if *stmt_kind == kind => Some(answered_body(&kind, body.clone())),
                _ => None,
            })
            .collect();
        if !runs_in_declaration_order(&kind) {
            bodies.reverse();
        }
        match bodies.len() {
            0 => Value::NIL,
            1 => phaser_block(data, bodies.remove(0)),
            // Each phaser keeps its own lexical scope.
            _ => phaser_block(data, bodies.into_iter().map(Stmt::Block).collect()),
        }
    }
}

/// The body of a phaser as code that is called. A `QUIT` answers `Nil` for an
/// exception a `when` or a `default` of its own took, and the exception for
/// any other; the rest answer as they are written.
// Cost: O(s), s = statements of `body`.
fn answered_body(kind: &PhaserKind, mut body: Vec<Stmt>) -> Vec<Stmt> {
    if *kind == PhaserKind::Quit {
        let nil = || Stmt::Expr(crate::ast::Expr::Literal(crate::ast::Literal::NIL));
        for stmt in &mut body {
            if let Stmt::When { body, .. } | Stmt::Default(body) = stmt {
                body.push(nil());
            }
        }
        body.push(Stmt::Expr(crate::ast::Expr::Var("_".to_string())));
    }
    body
}

/// A `Block` that runs `body` in `data`'s captured scope, with no
/// signature: rakudo's phaser blocks take no parameters.
// The compiler forces the capture of the enclosing variables a phaser body
// names (`Stmt::Phaser` in `compile_stmt`), so a write reaches them.
// Cost: O(1) plus the clone of the captured `SubData` fields.
fn phaser_block(data: &crate::value::SubData, body: Vec<Stmt>) -> Value {
    let mut phaser = data.clone();
    // A code object of its own, as in rakudo: sharing the block's id would
    // make a `$!do` bound on the block (ParaSeq binds one on its mapper
    // for `FIRST`) the body this phaser runs too, since an anonymous
    // block's wrap chain is keyed by its id (#18024).
    phaser.id = crate::value::next_instance_id();
    phaser.is_rebuilt = false;
    phaser.routine_cell = phaser.routine_cell.forked();
    phaser.params = std::sync::Arc::new(Vec::new());
    phaser.param_defs = std::sync::Arc::new(Vec::new());
    compile_phaser_body(&mut phaser, body);
    Value::sub_value(crate::gc::Gc::new(phaser))
}

/// Make `phaser` (a copy of its block's `SubData`) run `body`, a phaser
/// statement's body, as the shared compiled chunk for that text and
/// signature instead of an AST body the tree-walk carrier recompiles.
// Cost: O(1) after the first request for this body and signature; O(b)
// once, b = size of the body.
pub(crate) fn compile_phaser_body(phaser: &mut crate::value::SubData, body: Vec<Stmt>) {
    phaser.body = std::sync::Arc::new(body);
    phaser.is_bare_block = true;
    phaser.compiled_routine = None;
    let key = {
        use std::hash::{Hash, Hasher};
        let mut hasher = std::collections::hash_map::DefaultHasher::new();
        format!("{:?}{:?}{:?}", phaser.body, phaser.params, phaser.param_defs)
            .hash(&mut hasher);
        format!("phaser:{:x}", hasher.finish())
    };
    let (code, fns) = crate::runtime::synthesized_closure_code(
        &key,
        &phaser.params,
        &phaser.param_defs,
        &phaser.body,
    );
    phaser.compiled_code = Some(code);
    phaser.compiled_fns = Some(fns);
}
