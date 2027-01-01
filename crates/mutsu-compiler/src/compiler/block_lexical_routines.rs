//! A mainline block's lexical routines (ADR-20766, the routine half).
//!
//! A `sub`/`my sub` declared in a block of a compilation unit's mainline (a
//! bare block, an `if`/`with`/`given` body, a loop body) is lexical to that
//! block. mutsu used to register it in the flat routine registry under the
//! same key as a unit-level routine of that name, for the block's lifetime,
//! so a unit-level routine called from inside the block resolved its free
//! `h()` to the block's `h`:
//!
//! ```raku
//! sub h {"top"}; sub f { h() }; { my sub h {"inner"}; say f() }   # rakudo: top
//! ```
//!
//! Inside a routine body ADR-0113 already keeps such a routine out of the
//! registry (a frame lexical). This pass extends that to a mainline block:
//! the block's routine registers nothing, and only the code that can see it
//! lexically calls it -- the block's own call sites, the routines declared in
//! the block and the closures created there. A unit-level routine's call of
//! the name then finds the unit's routine through the registry.
//!
//! A nested block of a routine body (a loop body, an `if` branch) is treated the
//! same way: ADR-0113's own pass covers only the body's direct statements, and
//! the registry path registered the routine again on every pass of the loop.
//!
//! The block shares its chunk with the rest of the mainline, so a chunk-wide
//! entry in [`CompiledCode::lexical_routines`] would also capture the
//! mainline's calls of the unit's `h` outside the block. The block's own call
//! sites get a name constant of their own instead, and
//! [`CompiledCode::block_lexical_routines`] maps exactly that constant to the
//! routine; the routines and closures declared in the block are separate
//! chunks, which get chunk-wide entries as in ADR-0113.
//!
//! The proof is ADR-0113's (`frame_lexical_routines.rs`), with the scope
//! narrowed to the block: its AST half runs when the block's routines are
//! hoisted, and its bytecode half when the block's scope closes. A closure
//! created in the block keeps reaching the routine through the per-activation
//! `&name` upvalue of `block_lexsubs.rs`, which is now built from the
//! frame-lexical definition. A routine the proof rejects keeps the registry
//! path.

use super::frame_lexical_ast_scan::{AstScan, stmt_names};
use super::frame_lexical_routines::{closure_pool_slots, scan_chunk, scan_ops, visit_code};
use super::*;
use crate::ast_visit::Visit;
use crate::opcode::{CompiledCode, FrameLexicalRef, RwArgCallee};
use crate::param_code::ParamCode;
use std::collections::{HashMap, HashSet};

/// The symbol of the string constant at `idx`, `None` for any other
/// constant.
// Cost: O(1) amortized (one intern).
fn str_const_sym(code: &CompiledCode, idx: u32) -> Option<Symbol> {
    match code.constants.get(idx as usize).map(Value::view) {
        Some(crate::value::ValueView::Str(s)) => Some(Symbol::intern(s.as_str())),
        _ => None,
    }
}

/// The name constant of a bare call, or of the mark that asks the callee of a
/// bare call whether an argument's container is wanted: the mark has to name
/// the routine the call names.
// Cost: O(1).
fn bare_call_name(op: &mut OpCode) -> Option<&mut u32> {
    match op {
        OpCode::CallFunc { name_idx, .. } | OpCode::CallFuncNamed { name_idx, .. } => {
            Some(name_idx)
        }
        OpCode::MarkRwArgRefContext { callee_idx, .. } => Some(callee_idx),
        _ => match op.rw_arg_callee_mut()? {
            RwArgCallee::Named { name_idx } => Some(name_idx),
            _ => None,
        },
    }
}

/// What a mainline block that may hold block-lexical routines recorded when
/// its routines were hoisted, for the check when its scope closes.
#[derive(Clone)]
pub struct BlockLexMark {
    /// `local_scopes.len()` once the block's own frame is pushed.
    level: usize,
    op_start: usize,
    plan_start: usize,
    closure_start: usize,
    /// The compiled routine bodies that existed before the block: every
    /// other one was declared inside it.
    fns_before: HashSet<Symbol>,
    /// The routines the AST half accepted.
    names: HashSet<Symbol>,
    /// Every routine the block's own statements declare.
    declared: HashSet<Symbol>,
}

impl Compiler {
    /// The scope level a block's routines are hoisted into: the innermost
    /// active scope, or the one about to be entered when its frame is still
    /// pending (a `for` body hoists before its frame is pushed).
    pub(super) fn hoist_level(&self) -> usize {
        self.local_scopes.len() + usize::from(self.pending_scope_frame.is_some())
    }

    /// Run the AST half of the proof for a mainline block whose routines are
    /// about to be hoisted, and record what its bytecode half needs.
    // Cost: O(n), n = size of `stmts`' AST, plus O(F) to note the compiled
    // routine bodies (F of them) when a candidate passes.
    pub(super) fn begin_block_lexical_routines(&mut self, stmts: &[Stmt]) {
        // A routine's nested blocks count too; a closure body's do not.
        if self.in_lexical_scope && !self.is_routine {
            return;
        }
        let level = self.hoist_level();
        // The unit's own top level is not a block, nor is a routine's body
        // (`frame_lexical_routines.rs` has that one); nor is a frame already
        // marked.
        if level <= self.unit_root_scope + 1 + self.routine_body_extra_scopes
            || self.decl_transparent_levels.last() == Some(&level)
            || self
                .block_lex_marks
                .last()
                .is_some_and(|m| m.level >= level)
        {
            return;
        }
        let candidates: Vec<Symbol> = self
            .frame_lexical_candidates(stmts, false)
            .into_iter()
            .filter(|name| {
                stmts.iter().any(|s| {
                    matches!(s, Stmt::SubDecl { name: n, scope, .. }
                        if n == name && *scope != crate::ast::SubScope::Our
                            && *scope != crate::ast::SubScope::Anon)
                })
            })
            .collect();
        if candidates.is_empty() {
            return;
        }
        let declared: HashSet<Symbol> = stmts
            .iter()
            .filter_map(|s| match s {
                Stmt::SubDecl { name, .. } => Some(*name),
                _ => None,
            })
            .collect();
        let mut scan = AstScan {
            names: candidates.iter().map(|n| n.as_str().to_string()).collect(),
            ..AstScan::default()
        };
        scan.scan(stmts);
        if scan.reject_all {
            return;
        }
        // A string the block hands to a routine may be evaluated where it
        // was called from (`throws-like 'h()', ...`), by name: a candidate it
        // spells keeps the registry path.
        let mut strings = StringMentions {
            names: &scan.names,
            found: HashSet::new(),
        };
        for stmt in stmts {
            strings.visit_stmt(stmt);
        }
        let spelled = strings.found;
        // A `&name` read in the block's own code resolves by name (slice 1
        // gives only a call site its own constant), so such a routine keeps
        // the registry path.
        let names: HashSet<Symbol> = candidates
            .into_iter()
            .filter(|n| {
                let s = n.as_str();
                !scan.rejected.contains(s)
                    && !spelled.contains(s)
                    && !scan.values.contains(s)
                    && scan.decls.get(s) == Some(&1)
            })
            .collect();
        if names.is_empty() {
            return;
        }
        self.block_lex_marks.push(BlockLexMark {
            level,
            op_start: self.code.ops.len(),
            plan_start: self.code.sub_decl_plans.len(),
            closure_start: self.code.closure_compiled_codes.len(),
            fns_before: self.compiled_functions.keys().copied().collect(),
            names,
            declared,
        });
    }

    /// The bytecode half, when the scope at `level` closes: settle which of
    /// its candidates are frame lexicals, and equip their call sites.
    // Cost: O(r + c + f), r = the block's ops, c = the closures and f = the
    // routine bodies compiled inside it (each scanned once).
    pub(super) fn finish_block_lexical_routines(&mut self, level: usize) {
        if !self
            .block_lex_marks
            .last()
            .is_some_and(|m| m.level == level)
        {
            return;
        }
        let Some(mark) = self.block_lex_marks.pop() else {
            return;
        };
        let mut names = mark.names;
        let plan_end = self.code.sub_decl_plans.len();
        let op_end = self.code.ops.len();
        if mark.plan_start > plan_end || mark.op_start > op_end {
            return;
        }

        // Each name's declaration plans (the hoisted and the in-sequence
        // registration) must agree on one compiled body, which keeps no
        // `state` (ADR-0113).
        let mut refs: HashMap<Symbol, FrameLexicalRef> = HashMap::new();
        let mut bodies: HashMap<Symbol, Symbol> = HashMap::new();
        for name in names.clone() {
            // A plan-only hoist (a `for` body hoists its routines twice)
            // carries no body key of its own; it declares the same body.
            let keys: Vec<&Vec<Symbol>> = self.code.sub_decl_plans[mark.plan_start..]
                .iter()
                .filter(|p| p.name == name && !p.compiled_routine_keys.is_empty())
                .map(|p| &p.compiled_routine_keys)
                .collect();
            let key = match keys.first() {
                Some(k) if k.len() == 1 && keys.iter().all(|other| *other == *k) => k[0],
                _ => {
                    names.remove(&name);
                    continue;
                }
            };
            let Some(cf) = self.compiled_functions.get(&key) else {
                names.remove(&name);
                continue;
            };
            let mut stateful = cf.is_cached;
            visit_code(&cf.code, &mut |c| {
                stateful |= !c.state_locals.is_empty() || c.has_once;
            });
            if stateful {
                names.remove(&name);
                continue;
            }
            bodies.insert(name, key);
            refs.insert(
                name,
                FrameLexicalRef {
                    name,
                    package: Symbol::intern(&cf.package),
                    fingerprint: cf.fingerprint,
                },
            );
        }
        if names.is_empty() {
            return;
        }

        // The routines declared directly in the block's statements (and in
        // its nested blocks) may call the candidates; any other routine
        // compiled inside the block (one declared in a closure) is not
        // equipped, so naming a candidate disqualifies it.
        let owned: HashSet<Symbol> = self.code.sub_decl_plans[mark.plan_start..]
            .iter()
            .flat_map(|p| p.compiled_routine_keys.iter().copied())
            .collect();
        let added: Vec<Symbol> = self
            .compiled_functions
            .keys()
            .copied()
            .filter(|k| !mark.fns_before.contains(k))
            .collect();
        let range = mark.op_start..op_end;
        let mut called = Vec::new();
        let mut bad = Vec::new();
        scan_ops(&self.code, range.clone(), &names, &mut called, &mut bad);
        // Only a plain call site gets the block's constant: a statically
        // linked one or a `&name` read in the block's own code keeps the
        // name-keyed path.
        for op in &self.code.ops[range.clone()] {
            match op {
                OpCode::CallTrir { site, .. } => {
                    if let Some(s) = self.code.trir_call_sites.get(*site as usize) {
                        bad.push(s.name);
                    }
                }
                OpCode::GetCodeVar(idx) | OpCode::GetCodeVarLocal { name_idx: idx, .. } => {
                    if let Some(sym) = str_const_sym(&self.code, *idx) {
                        bad.push(sym);
                    }
                }
                _ => {}
            }
        }
        if !self.code.stmt_pool.is_empty() {
            let (compiled_slots, ast_slots) = closure_pool_slots(&self.code, range.clone());
            for idx in ast_slots.iter().filter(|i| !compiled_slots.contains(i)) {
                if let Some(stmt) = self.code.stmt_pool.get(*idx as usize) {
                    for sym in &names {
                        if stmt_names(stmt, sym.as_str()) {
                            bad.push(*sym);
                        }
                    }
                }
            }
        }
        // A closure in the block reads the routine as the `&name` upvalue
        // `block_lexsubs.rs` binds per activation (its `lexsub_refs`), which
        // `bind_lexsub_upvalues` builds from the frame-lexical definition.
        // A plain call from another chunk -- a closure, or a sibling routine
        // -- goes straight to the routine's body instead.
        let mut called_elsewhere: Vec<Symbol> = Vec::new();
        for nested in &self.code.closure_compiled_codes[mark.closure_start..] {
            visit_code(nested, &mut |c| {
                let (calls, wrong) = scan_chunk(c, &names);
                bad.extend(wrong.into_iter().filter(|n| !c.lexsub_refs.contains(n)));
                called_elsewhere.extend(calls);
            });
        }
        for key in &added {
            if let Some(cf) = self.compiled_functions.get(key) {
                // An `our sub` of the block holds the binding of the routine
                // that the block registers (`next_body_escapes_block`).
                if cf.code.is_routine {
                    bad.extend(cf.code.lexsub_refs.iter().copied());
                }
                visit_code(&cf.code, &mut |c| {
                    let (calls, wrong) = scan_chunk(c, &names);
                    bad.extend(wrong.into_iter().filter(|n| !c.lexsub_refs.contains(n)));
                    if !owned.contains(key) {
                        bad.extend(calls.iter().copied());
                    }
                    called_elsewhere
                        .extend(calls.into_iter().filter(|n| bodies.get(n) != Some(key)));
                });
                // A parameter's default, `where` or shape chunk runs from the
                // binder, which no lexical routine table equips.
                for pd in cf.param_defs.iter() {
                    if let Some(chunks) = pd.code.chunks() {
                        for chunk in chunks
                            .where_chunk
                            .iter()
                            .chain(chunks.default_chunk.iter())
                            .chain(chunks.shape_chunks.iter().flatten())
                        {
                            visit_code(&chunk.code, &mut |c| {
                                let (calls, wrong) = scan_chunk(c, &names);
                                bad.extend(calls);
                                bad.extend(wrong);
                            });
                        }
                    }
                }
            }
        }
        // In a routine's body a routine with free variables reads them through
        // the per-activation aliases of ADR-0114, as one declared directly in
        // the body does. A mainline block has no activation to hang them on:
        // there such a routine keeps the registry path and its captures
        // (giving it one is ADR-20766 §2 step 4, a later slice).
        let free_vars_refuse = !self.is_routine;
        let _ = called_elsewhere;
        for name in &names {
            let free = bodies
                .get(name)
                .and_then(|k| self.compiled_functions.get(k))
                .is_some_and(|cf| {
                    let mut any = false;
                    // A body reading its call's capture (`nqp::usecapture`)
                    // needs the full call paths that record it.
                    visit_code(&cf.code, &mut |c| {
                        any |= (free_vars_refuse && !c.free_var_syms.is_empty()) || c.uses_capture
                    });
                    any
                });
            if free {
                bad.push(*name);
            }
        }
        names.retain(|n| !bad.contains(n));
        // A frame-lexical routine calling a sibling that keeps the registry
        // path would miss it once the block has exited (an escaped closure
        // calling the routine), where the sibling's own activation capture
        // finds it: such a caller keeps the registry path too, to a fixpoint.
        loop {
            let fallen: HashSet<Symbol> = mark
                .declared
                .iter()
                .copied()
                .filter(|n| !names.contains(n))
                .collect();
            if fallen.is_empty() {
                break;
            }
            let before = names.len();
            names.retain(|name| {
                let Some(cf) = bodies
                    .get(name)
                    .and_then(|k| self.compiled_functions.get(k))
                else {
                    return false;
                };
                let mut calls_fallen = false;
                visit_code(&cf.code, &mut |c| {
                    let (calls, wrong) = scan_chunk(c, &fallen);
                    calls_fallen |= !calls.is_empty() || !wrong.is_empty();
                });
                !calls_fallen
            });
            if names.len() == before {
                break;
            }
        }
        if names.is_empty() {
            return;
        }
        let final_refs = super::frame_lexical_routines::sorted_refs(names.iter().map(|n| refs[n]));

        for plan in &mut self.code.sub_decl_plans[mark.plan_start..] {
            if names.contains(&plan.name) {
                if plan.compiled_routine_keys.is_empty() {
                    plan.compiled_routine_keys = vec![bodies[&plan.name]];
                }
                plan.frame_lexical = Some(refs[&plan.name]);
                plan.frame_lexical_value = false;
            }
        }
        // The block's own call sites: one constant per routine, so the
        // chunk's other sites of the name keep resolving by name.
        for r in &final_refs {
            let mut fresh: Option<u32> = None;
            for i in range.clone() {
                let Some(idx) = bare_call_name(&mut self.code.ops[i]).copied() else {
                    continue;
                };
                if str_const_sym(&self.code, idx) != Some(r.name)
                    || self
                        .code
                        .block_lexical_routines
                        .iter()
                        .any(|(taken, _)| *taken == idx)
                {
                    continue;
                }
                let new_idx = *fresh.get_or_insert_with(|| {
                    self.code
                        .add_unshared_constant(Value::str(r.name.as_str().to_string()))
                });
                if let Some(idx) = bare_call_name(&mut self.code.ops[i]) {
                    *idx = new_idx;
                }
            }
            if let Some(idx) = fresh {
                self.code.block_lexical_routines.push((idx, *r));
            }
        }
        // The closures created in the block and the routines declared in it
        // are chunks of their own, inside the block: a chunk-wide entry.
        // A closure reading the routine as its `&name` upvalue gets the entry
        // too: `bind_lexsub_upvalues` finds the routine there.
        let wants = |c: &CompiledCode| {
            !scan_chunk(c, &names).0.is_empty() || c.lexsub_refs.iter().any(|n| names.contains(n))
        };
        let mut equip = |c: &mut CompiledCode| {
            let mut syms = scan_chunk(c, &names).0;
            syms.extend(c.lexsub_refs.iter().copied().filter(|n| names.contains(n)));
            for sym in syms {
                if let Some(r) = final_refs.iter().find(|r| r.name == sym)
                    && !c.lexical_routines.contains(r)
                {
                    c.lexical_routines.push(*r);
                }
            }
        };
        for i in mark.closure_start..self.code.closure_compiled_codes.len() {
            let mut any = false;
            visit_code(&self.code.closure_compiled_codes[i], &mut |c| {
                any |= wants(c)
            });
            if any {
                let nested = std::sync::Arc::make_mut(&mut self.code.closure_compiled_codes[i]);
                super::frame_lexical_routines::visit_code_mut(nested, &wants, &mut equip);
            }
        }
        super::frame_lexical_inherit::mark_lexical_subtree(&mut self.code);
        for key in owned.iter().filter(|k| added.contains(k)) {
            let any = self.compiled_functions.get(key).is_some_and(|cf| {
                let mut any = false;
                visit_code(&cf.code, &mut |c| any |= wants(c));
                any
            });
            if !any {
                continue;
            }
            if let Some(cf) = self.compiled_functions.make_mut(key) {
                let code = std::sync::Arc::make_mut(&mut cf.code);
                super::frame_lexical_routines::visit_code_mut(code, &wants, &mut equip);
                super::frame_lexical_inherit::mark_lexical_subtree(code);
            }
        }
        // A declared routine's TRIR body reaches a sibling through the same
        // table (as in ADR-0113's pass).
        for key in &owned {
            let Some(chunk) = self
                .compiled_functions
                .get(key)
                .and_then(|cf| cf.trir.as_ref())
            else {
                continue;
            };
            let called: Vec<FrameLexicalRef> = final_refs
                .iter()
                .filter(|r| {
                    chunk.calls.iter().any(|c| {
                        c.name == r.name && matches!(c.callee, crate::trir_ir::TrCallee::Generic)
                    })
                })
                .copied()
                .collect();
            if !called.is_empty() {
                let _ = chunk.lexical_routines.set(called);
            }
        }
    }
}

/// The candidate names a string literal of the block spells as a word.
struct StringMentions<'n> {
    names: &'n HashSet<String>,
    found: HashSet<String>,
}

impl<'ast> crate::ast_visit::Visit<'ast> for StringMentions<'_> {
    fn visit_expr(&mut self, expr: &'ast crate::ast::Expr) {
        if let crate::ast::Expr::Literal(v) = expr
            && let crate::ast::LitView::Str(text) = v.view()
        {
            for name in self.names {
                if crate::ast_visit::contains_word(text, name) {
                    self.found.insert(name.clone());
                }
            }
        }
        crate::ast_visit::walk_expr(self, expr);
    }
}
