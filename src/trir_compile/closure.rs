//! Capture-free closure literals in a TRIR body (ADR-20992 B.6).
//!
//! A TRIR frame's slots are never published to an env a closure could
//! capture, so a closure that names any free lexical stays declined. One
//! that names none (`*.key`, `*.Str`) resolves nothing through its captured
//! scope, so which activation that scope stands for is unobservable: such a
//! literal is built by the VM's own closure builder from the template the
//! routine's bytecode compile already produced ([`TrOp::MakeClosure`]).
//!
//! Two checks decide "names no free lexical", and both must agree:
//!
//! - the AST of the literal, through [`Visit`]: only `*`, literals and
//!   statically named method calls on them, and no name of any kind but a
//!   method name (no variable, no `&sub`, no bare routine name, no
//!   operator a lexical `&infix:<...>` could override);
//! - the template's compiled body: no free variable, no lexical sub, no
//!   `OUTER::`, no nested closure, no `state`, no `&?ROUTINE`, no shared
//!   `$/` / `$!` or topic, and no by-name reflective capture.

use super::TrirCompiler;
use crate::ast::Expr;
use crate::ast_visit::{NameKind, Visit, walk_expr};
use crate::opcode::{CompiledCode, OpCode};
use crate::trir_ir::{TrClosure, TrKind, TrOp};
use std::hash::{Hash, Hasher};
use std::sync::Arc;

/// The `MakeLambda` each WhateverCode literal of a routine body compiled to
/// (ADR-20992 B.6), recorded by the bytecode compiler and read by the TRIR
/// compile of the same body.
///
/// Keyed by the address of the literal's `Expr::WhateverCurry` node: the
/// TRIR compile walks the very AST the bytecode compile did, which is alive
/// across both, so a live node's address names that node alone. A node
/// the bytecode compile recorded from a temporary copy that has since been
/// freed could share an address with a TRIR temporary, so each entry also
/// carries a structural hash of the literal's body, and a mismatch is a
/// miss (the routine then declines).
#[derive(Default, Clone, Debug)]
pub(crate) struct WhateverSites(rustc_hash::FxHashMap<usize, WhateverSite>);

#[derive(Clone, Copy, Debug)]
struct WhateverSite {
    /// The `MakeLambda`'s `Stmt::SubDecl` index.
    stmt: u32,
    /// The `MakeLambda`'s `closure_compiled_codes` index.
    cc: u32,
    /// The structural hash of the literal's body.
    shape: u64,
}

// Cost: O(b), b = size of `body`.
fn body_shape(body: &Expr) -> u64 {
    let mut h = std::hash::DefaultHasher::new();
    body.hash(&mut h);
    h.finish()
}

impl WhateverSites {
    /// Record that the literal `node` (with body `body`) compiled to
    /// `MakeLambda(stmt, Some(cc), true)`.
    // Cost: O(b), b = size of `body`.
    pub(crate) fn record(&mut self, node: &Expr, body: &Expr, stmt: u32, cc: u32) {
        let shape = body_shape(body);
        self.0.insert(
            node as *const Expr as usize,
            WhateverSite { stmt, cc, shape },
        );
    }

    /// The template `(stmt, cc)` recorded for `node`, if its body matches.
    // Cost: O(b), b = size of `body`.
    fn get(&self, node: &Expr, body: &Expr) -> Option<(u32, u32)> {
        let site = self.0.get(&(node as *const Expr as usize))?;
        (site.shape == body_shape(body)).then_some((site.stmt, site.cc))
    }
}

/// Whether an expression could name a free lexical (see the module docs).
#[derive(Default)]
struct FreeLexicalProbe {
    may_name_free: bool,
}

impl<'ast> Visit<'ast> for FreeLexicalProbe {
    // Cost: O(1) per node.
    fn visit_expr(&mut self, expr: &'ast Expr) {
        match expr {
            Expr::Whatever
            | Expr::WhateverArg
            | Expr::Literal(_)
            | Expr::Grouped(_)
            | Expr::MethodCall { quoted: false, .. } => walk_expr(self, expr),
            _ => self.may_name_free = true,
        }
    }

    // Cost: O(1).
    fn visit_name(&mut self, _name: &str, kind: NameKind) {
        if kind != NameKind::Method {
            self.may_name_free = true;
        }
    }
}

/// Whether a closure's compiled body captures nothing from its creator.
// Cost: O(1).
fn compiled_body_is_capture_free(cc: &CompiledCode) -> bool {
    cc.free_var_syms.is_empty()
        && cc.forced_free_var_syms.is_empty()
        && cc.lexsub_refs.is_empty()
        && cc.outer_ref_names.is_empty()
        && cc.closure_compiled_codes.is_empty()
        && cc.state_locals.is_empty()
        && !cc.reads_routine_magical
        && !cc.needs_reflective_capture
        // `$/` / `$!` shared with the creating block.
        && !cc.uses_routine_state
        // A topic not its own (a WhateverCode binds `$_` as its parameter).
        && !(cc.reads_topic && !cc.locals_sym.contains(&crate::symbol::wk::topic()))
        && !cc.lexical_subtree
}

/// The routine-level gate: a routine whose only inner code is capture-free
/// WhateverCode literals may be offered to the TRIR compiler, which then
/// builds each through [`TrirCompiler::compile_whatever_closure`] or
/// declines. A routine that declares an inner routine or calls a code value
/// stays on the bytecode path.
// Cost: O(n + c), n = ops in the routine's chunk, c = its closure literals.
pub(crate) fn admits_inner_closures(cf: &crate::opcode::CompiledFunction) -> bool {
    cf.inner_subs_are_closures
        && !cf.code.ops.iter().any(|op| {
            matches!(
                op,
                OpCode::CallOnValue { .. } | OpCode::CallOnCodeVar { .. }
            )
        })
        && cf
            .code
            .closure_compiled_codes
            .iter()
            .all(|cc| cc.is_whatever_code && compiled_body_is_capture_free(cc))
}

impl TrirCompiler<'_> {
    /// `node` = `WhateverCurry(body, _)` in a TRIR body: a
    /// [`TrOp::MakeClosure`] when the literal is capture-free and its
    /// template is found, else a decline.
    ///
    /// The template is the closure the bytecode compile of this same routine
    /// built for this very literal ([`WhateverSites`]).
    // Cost: O(b), b = size of the literal's body (once per literal, at
    // compile time).
    pub(super) fn compile_whatever_closure(&mut self, node: &Expr, body: &Expr) -> Option<TrKind> {
        let mut probe = FreeLexicalProbe::default();
        probe.visit_expr(body);
        if probe.may_name_free {
            self.note_decline(|| "a closure that may name a free lexical".to_string());
            return None;
        }
        let Some((code, sites)) = self.closure_templates else {
            self.note_decline(|| "a closure with no template".to_string());
            return None;
        };
        let template = sites.get(node, body).and_then(|(idx, cc)| {
            let cc = code.closure_compiled_codes.get(cc as usize)?;
            cc.is_whatever_code.then(|| (idx, cc.clone()))
        });
        let Some((idx, cc)) = template else {
            self.note_decline(|| "a closure with no template".to_string());
            return None;
        };
        if !compiled_body_is_capture_free(&cc) {
            self.note_decline(|| "a closure that captures".to_string());
            return None;
        }
        let stmt = code.stmt_pool.get(idx as usize)?.clone();
        if self.closures.len() >= u16::MAX as usize {
            return None;
        }
        let mut mini = CompiledCode::new();
        mini.stmt_pool.push(stmt);
        mini.closure_compiled_codes.push(cc);
        let slot = self.closures.len() as u16;
        self.closures.push(TrClosure {
            code: Arc::new(mini),
            is_whatever_code: true,
        });
        self.ops.push(TrOp::MakeClosure(slot));
        Some(TrKind::Obj)
    }
}
