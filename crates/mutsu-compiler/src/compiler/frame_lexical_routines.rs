//! Frame-lexical routines (ADR-0113).
//!
//! A `my sub` declared directly in a routine body used to be installed into
//! the program-global routine registry on every call of that routine and
//! taken out again on return (the registry snapshot/restore that makes it
//! lexical). That cost the enclosing routine every light call path
//! (`has_inner_subs`), moved `fn_resolve_gen` twice per call, and resolved
//! every call to the inner sub by name through the registry.
//!
//! When the only things the enclosing body ever does with such a sub are to
//! call it by its bare name and read it as a bare `&name`, none of that is
//! observable: nothing can see the registry entry, and a `&name` read is
//! served by the chunk's lexical table (the code object is built at the point
//! of use). This pass proves that from the body's AST and bytecode, then
//!
//! - marks the declaration plans `frame_lexical`, so executing them derives
//!   the routine's definition once per interpreter and registers nothing;
//! - lists the routine in [`CompiledCode::lexical_routines`] of every chunk
//!   that calls it or reads `&name`, so those call sites dispatch straight to
//!   the routine's compiled body without any name resolution, and `&name`
//!   builds the code object from the routine's derived definition.
//!
//! Anything the proof cannot cover leaves the declaration exactly as before.

use super::frame_lexical_ast_scan::{AstScan, stmt_names};
use super::*;
use crate::opcode::{CompiledCode, FrameLexicalRef};
use crate::value::ValueView;
use std::collections::{HashMap, HashSet};

/// Parameter traits the plain call paths bind themselves.
const PLAIN_PARAM_TRAITS: &[&str] = &["copy", "rw", "raw", "readonly"];

/// Every chunk reachable from `code` through nested closures, depth first.
pub(super) fn visit_code(code: &CompiledCode, f: &mut impl FnMut(&CompiledCode)) {
    f(code);
    for nested in &code.closure_compiled_codes {
        visit_code(nested, f);
    }
}

/// [`visit_code`] with mutable access. A nested closure chunk is copied out
/// of its `Arc` only when `wants` says `f` has something to change in it.
pub(super) fn visit_code_mut(
    code: &mut CompiledCode,
    wants: &impl Fn(&CompiledCode) -> bool,
    f: &mut impl FnMut(&mut CompiledCode),
) {
    if wants(code) {
        f(code);
    }
    for nested in &mut code.closure_compiled_codes {
        let mut any = false;
        visit_code(nested, &mut |c| any |= wants(c));
        if any {
            visit_code_mut(std::sync::Arc::make_mut(nested), wants, f);
        }
    }
}

/// The refs of a pass's surviving candidates, in a fixed order rather than
/// the hash order of the name set they come from: the TRIR call tables and
/// the call-site constants a pass derives are built in this order, and a
/// compiled unit must encode the same on every compile (the precompilation
/// cache, checked by `MUTSU_PRECOMP_VERIFY`).
// Cost: O(k log k), k = refs.
pub(super) fn sorted_refs(refs: impl Iterator<Item = FrameLexicalRef>) -> Vec<FrameLexicalRef> {
    let mut refs: Vec<FrameLexicalRef> = refs.collect();
    refs.sort_by(|a, b| {
        (a.name.as_str(), a.package.as_str(), a.fingerprint).cmp(&(
            b.name.as_str(),
            b.package.as_str(),
            b.fingerprint,
        ))
    });
    refs
}

/// Names of candidate routines this chunk calls by bare name or reads as a
/// bare `&name` code object (both served by [`CompiledCode::lexical_routines`]),
/// and the ones it references in a way the lexical table cannot serve.
pub(super) fn scan_chunk(
    code: &CompiledCode,
    names: &HashSet<Symbol>,
) -> (Vec<Symbol>, Vec<Symbol>) {
    let mut called = Vec::new();
    let mut bad = Vec::new();
    scan_ops(code, 0..code.ops.len(), names, &mut called, &mut bad);
    // A body stashed as AST and compiled at run time (a `gather` body) would
    // compile its calls without this chunk's table.
    // A closure literal's pool slot is exempt when every op that creates it
    // carries its compiled chunk: that chunk is what runs, and it is visited
    // (and equipped) as one of `closure_compiled_codes`.
    if !code.stmt_pool.is_empty() {
        let (compiled_slots, ast_slots) = closure_pool_slots(code, 0..code.ops.len());
        for (idx, stmt) in code.stmt_pool.iter().enumerate() {
            let idx = idx as u32;
            if compiled_slots.contains(&idx) && !ast_slots.contains(&idx) {
                continue;
            }
            for sym in names {
                if stmt_names(stmt, sym.as_str()) {
                    bad.push(*sym);
                }
            }
        }
    }
    (called, bad)
}

/// The `stmt_pool` slots the ops in `range` create closures from with their
/// compiled chunk, and the ones they create from the AST alone.
// Cost: O(r), r = ops in `range`.
pub(super) fn closure_pool_slots(
    code: &CompiledCode,
    range: std::ops::Range<usize>,
) -> (HashSet<u32>, HashSet<u32>) {
    let mut compiled_slots: HashSet<u32> = HashSet::new();
    let mut ast_slots: HashSet<u32> = HashSet::new();
    for op in &code.ops[range] {
        if let OpCode::MakeAnonSub(idx, cc, _)
        | OpCode::MakeAnonSubParams(idx, cc, _, _, _)
        | OpCode::MakeLambda(idx, cc, _)
        | OpCode::MakeBlockClosure(idx, cc) = op
        {
            if cc.is_some() {
                compiled_slots.insert(*idx);
            } else {
                ast_slots.insert(*idx);
            }
        }
        if let OpCode::WheneverScope {
            body_idx, phasers, ..
        } = op
        {
            compiled_slots.insert(*body_idx);
            compiled_slots.extend(phasers.iter().map(|phaser| phaser.body_idx));
        }
    }
    (compiled_slots, ast_slots)
}

/// [`scan_chunk`]'s bytecode half over the ops in `range`: the candidate
/// names those ops call by bare name or read as a bare `&name` go to
/// `called`, the ones they reference otherwise to `bad`.
// Cost: O(r), r = ops in `range`.
pub(super) fn scan_ops(
    code: &CompiledCode,
    range: std::ops::Range<usize>,
    names: &HashSet<Symbol>,
    called: &mut Vec<Symbol>,
    bad: &mut Vec<Symbol>,
) {
    let const_sym = |idx: u32| -> Option<Symbol> {
        match code.constants.get(idx as usize).map(Value::view) {
            Some(ValueView::Str(s)) => {
                let s = s.as_str();
                let bare = s.strip_prefix('&').unwrap_or(s);
                let bare = bare.rsplit("::").next().unwrap_or(bare);
                Symbol::lookup(bare).filter(|sym| names.contains(sym))
            }
            _ => None,
        }
    };
    for op in &code.ops[range] {
        // A statically linked call carries its callee in its site, not in a
        // name constant. Its cold fallback reaches a frame lexical through
        // this chunk's lexical table, so it counts as a bare call.
        if let OpCode::CallTrir { site, .. } = op {
            if let Some(s) = code.trir_call_sites.get(*site as usize)
                && names.contains(&s.name)
            {
                called.push(s.name);
            }
            continue;
        }
        let callee = CompiledCode::op_callee_name_const_idx(op);
        if let Some(idx) = callee {
            if let Some(sym) = const_sym(idx) {
                let exact = matches!(
                    code.constants.get(idx as usize).map(Value::view),
                    Some(ValueView::Str(s)) if s.as_str() == sym.as_str()
                );
                if exact {
                    called.push(sym)
                } else {
                    bad.push(sym)
                }
            }
            continue;
        }
        // `&name` as a value: the lexical table builds the code object.
        if let OpCode::GetCodeVar(idx) | OpCode::GetCodeVarLocal { name_idx: idx, .. } = op
            && let Some(sym) = const_sym(*idx)
            && matches!(
                code.constants.get(*idx as usize).map(Value::view),
                Some(ValueView::Str(s)) if s.as_str() == sym.as_str()
            )
        {
            called.push(sym);
            continue;
        }
        // A variable op naming the bare `name` reads or writes `$name`, a
        // different symbol than the routine `&name`.
        if let Some(idx) = CompiledCode::op_name_const_idx(op)
            && matches!(
                code.constants.get(idx as usize).map(Value::view),
                Some(ValueView::Str(s)) if Symbol::lookup(s.as_str()).is_some_and(|sym| names.contains(&sym))
            )
        {
            continue;
        }
        let other = CompiledCode::op_code_var_read_const_idx(op)
            .or_else(|| CompiledCode::op_name_const_idx(op))
            .or(match op {
                OpCode::LoadConst(idx) => Some(*idx),
                _ => None,
            });
        if let Some(sym) = other.and_then(const_sym) {
            bad.push(sym);
        }
    }
}

impl Compiler {
    /// The `my sub` declarations directly in `body` that are shaped for the
    /// frame-lexical treatment on their own (no traits, no multi, a plain
    /// name that no builtin answers to, not the body's value).
    pub(super) fn frame_lexical_candidates(&self, body: &[Stmt]) -> Vec<Symbol> {
        let last_decl = match crate::ast::last_value_stmt(body, crate::ast::TailSkip::Markers) {
            Some(Stmt::SubDecl { name, .. }) => Some(*name),
            _ => None,
        };
        let mut out = Vec::new();
        for stmt in body {
            let Stmt::SubDecl {
                name,
                name_expr: None,
                param_defs,
                associativity: None,
                precedence_trait: None,
                signature_alternates,
                multi: false,
                is_rw: false,
                is_raw: false,
                is_export: false,
                export_tags,
                is_test_assertion: false,
                supersede: false,
                custom_traits,
                ..
            } = stmt
            else {
                continue;
            };
            let s = name.as_str();
            let plain = s.starts_with(|c: char| c.is_alphabetic() || c == '_')
                && s.chars()
                    .all(|c| c.is_alphanumeric() || matches!(c, '_' | '-' | '\''));
            if !plain
                || !signature_alternates.is_empty()
                || !export_tags.is_empty()
                || !custom_traits
                    .iter()
                    .all(|(t, _)| crate::ast::routine_trait::is_core_mark(t))
                || Some(*name) == last_decl
                || self.lexical_dup_routines.contains(s)
                || crate::builtin_functions::is_builtin_function(s)
                || param_defs.iter().any(|pd| {
                    pd.traits
                        .iter()
                        .any(|t| !PLAIN_PARAM_TRAITS.contains(&t.as_str()))
                })
            {
                continue;
            }
            out.push(*name);
        }
        out
    }

    /// The routines of `body` its AST allows to be frame lexicals, and the
    /// scan that says so.
    // Cost: O(d), d = the statements of `body`, when no declaration is shaped
    // for it; else O(n), n = size of `body`'s AST.
    pub(super) fn frame_lexical_names(&self, body: &[Stmt]) -> (HashSet<Symbol>, AstScan) {
        let candidates = self.frame_lexical_candidates(body);
        if candidates.is_empty() {
            return Default::default();
        }
        let mut scan = AstScan {
            names: candidates.iter().map(|n| n.as_str().to_string()).collect(),
            ..AstScan::default()
        };
        scan.scan(body);
        if scan.reject_all {
            return (HashSet::new(), scan);
        }
        let names = candidates
            .into_iter()
            .filter(|n| {
                let s = n.as_str();
                !scan.rejected.contains(s) && scan.decls.get(s) == Some(&1)
            })
            .collect();
        (names, scan)
    }

    /// The pass itself; see the module doc comment. Runs on a routine body's
    /// compiler once the body is compiled, before its chunk is finalized.
    pub(super) fn resolve_frame_lexical_routines(&mut self, body: &[Stmt]) {
        let (mut names, scan) = self.frame_lexical_names(body);
        if names.is_empty() {
            return;
        }

        // Each name's declaration plans (the hoisted and the in-sequence
        // registration) must agree on one compiled body.
        let mut refs: HashMap<Symbol, (FrameLexicalRef, Symbol)> = HashMap::new();
        for name in names.clone() {
            let keys: Vec<&Vec<Symbol>> = self
                .code
                .sub_decl_plans
                .iter()
                .filter(|p| p.name == name)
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
            // `state`/`once` storage is keyed by the routine's registration
            // clone, which a frame-lexical routine never gets.
            let mut stateful = cf.is_cached;
            visit_code(&cf.code, &mut |c| {
                stateful |= !c.state_locals.is_empty() || c.has_once;
            });
            // A block's (a pointy or bare closure body's) routine is called
            // with the env of the frame it is called from, not a capture of
            // the block's activation, and a routine body's per-activation
            // free-variable aliases (`bind_lexsub_free_aliases`) are not
            // built for a block. So a block's routine with free variables, or
            // one reading its call's capture, keeps the registry path and its
            // per-activation capture (#17875), as for a mainline block
            // (`block_lexical_routines.rs`).
            let reads_outer = self.in_closure_body && !self.is_routine && {
                let mut any = false;
                visit_code(&cf.code, &mut |c| {
                    any |= !c.free_var_syms.is_empty() || c.uses_capture;
                });
                any
            };
            // A regex literal calls a rule of this body as `<g>`. The rule
            // leaves the registry when the body ends, so the routine carries
            // it in its activation capture.
            let calls_rule = self
                .code
                .lexical_rule_names()
                .any(|rule| cf.code.regex_calls_lexsub(rule));
            if stateful || reads_outer || calls_rule {
                names.remove(&name);
                continue;
            }
            let r = FrameLexicalRef {
                name,
                package: Symbol::intern(&cf.package),
                fingerprint: cf.fingerprint,
            };
            refs.insert(name, (r, key));
        }
        // A block's frame-lexical routine calling a sibling that keeps the
        // registry path would miss it once the block has exited (an escaped
        // `&g` calling `h`), where the sibling's own activation capture finds
        // it: such a caller keeps the registry path too, to a fixpoint. So
        // does a caller of a sibling whose registry entry goes when the
        // routine returns (`note_registered_lexsubs`).
        if (self.in_closure_body && !self.is_routine) || !self.registered_lexsubs.is_empty() {
            let declared: HashSet<Symbol> = body
                .iter()
                .filter_map(|s| match s {
                    Stmt::SubDecl { name, .. } => Some(*name),
                    _ => None,
                })
                .collect();
            loop {
                let fallen: HashSet<Symbol> = declared
                    .iter()
                    .copied()
                    .filter(|n| !names.contains(n))
                    .collect();
                if fallen.is_empty() {
                    break;
                }
                let before = names.len();
                names.retain(|name| {
                    let Some(cf) = refs
                        .get(name)
                        .and_then(|(_, key)| self.compiled_functions.get(key))
                    else {
                        return false;
                    };
                    let mut calls = false;
                    visit_code(&cf.code, &mut |c| {
                        calls |= !scan_chunk(c, &fallen).0.is_empty()
                    });
                    !calls
                });
                if names.len() == before {
                    break;
                }
            }
        }
        if names.is_empty() {
            return;
        }

        // Bodies this pass can equip with a lexical call table: the routine
        // body itself (and its closures) and every routine declared in it.
        // Anything else that mentions a candidate disqualifies it.
        let owned: HashSet<Symbol> = self
            .code
            .sub_decl_plans
            .iter()
            .flat_map(|p| p.compiled_routine_keys.iter().copied())
            .collect();
        let mut bad: HashSet<Symbol> = HashSet::new();
        visit_code(&self.code, &mut |c| bad.extend(scan_chunk(c, &names).1));
        for (key, cf) in self.compiled_functions.iter() {
            visit_code(&cf.code, &mut |c| {
                let (called, wrong) = scan_chunk(c, &names);
                bad.extend(wrong);
                if !owned.contains(key) {
                    bad.extend(called);
                }
            });
        }
        names.retain(|n| !bad.contains(n));
        if names.is_empty() {
            return;
        }
        let final_refs = sorted_refs(names.iter().map(|n| refs[n].0));

        for plan in &mut self.code.sub_decl_plans {
            if names.contains(&plan.name) {
                plan.frame_lexical = Some(refs[&plan.name].0);
                plan.frame_lexical_value = scan.values.contains(plan.name.as_str());
            }
        }
        self.drop_unused_routine_hoists(body, &names);
        let wants = |c: &CompiledCode| !scan_chunk(c, &names).0.is_empty();
        let mut equip = |c: &mut CompiledCode| {
            for sym in scan_chunk(c, &names).0 {
                if let Some(r) = final_refs.iter().find(|r| r.name == sym)
                    && !c.lexical_routines.contains(r)
                {
                    c.lexical_routines.push(*r);
                }
            }
        };
        visit_code_mut(&mut self.code, &wants, &mut equip);
        super::frame_lexical_inherit::mark_lexical_subtree(&mut self.code);
        let owned_callers: Vec<Symbol> = owned
            .iter()
            .copied()
            .filter(|key| {
                self.compiled_functions.get(key).is_some_and(|cf| {
                    let mut any = false;
                    visit_code(&cf.code, &mut |c| any |= wants(c));
                    any
                })
            })
            .collect();
        for key in owned_callers {
            if let Some(cf) = self.compiled_functions.make_mut(&key) {
                let code = std::sync::Arc::make_mut(&mut cf.code);
                visit_code_mut(code, &wants, &mut equip);
                super::frame_lexical_inherit::mark_lexical_subtree(code);
            }
        }
        // A declared routine's TRIR body reaches a sibling the same way: its
        // `CallGen` to the name dispatches to the frame-lexical routine, not
        // by name through a registry that does not hold it.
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
            // A body shared with another declaration was equipped by the
            // first pass that reached it: the same names denote the same
            // routines (the refs are keyed by body fingerprint).
            if !called.is_empty() {
                let _ = chunk.lexical_routines.set(called);
            }
        }
    }
}
