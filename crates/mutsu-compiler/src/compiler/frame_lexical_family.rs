//! The families a routine body declares with `my multi` (#25495), as frame
//! lexicals (ADR-0113).
//!
//! A family is one routine of the frame-lexical pass: its
//! [`FrameLexicalRef`] names the set of candidates, every declaration plan of
//! it carries that reference, and the interpreter derives the ranked set once
//! (`vm/vm_lexical_multi.rs`) instead of registering each candidate on every
//! call of the enclosing routine.

use super::frame_lexical_routines::visit_code;
use super::*;
use crate::opcode::FrameLexicalRef;

impl Compiler {
    /// The reference to the family `name` that `body` declares and the
    /// compiled bodies of its candidates; `None` when it keeps the registry
    /// path.
    // Cost: O(p * d + n), p = the body's declaration plans, d = its
    // statements, n = ops of the candidates' bodies.
    pub(super) fn lexical_family(
        &self,
        name: Symbol,
        body: &[Stmt],
    ) -> Option<(FrameLexicalRef, Vec<Symbol>)> {
        // An EVAL runs one text in many scopes: its outer family and its type
        // names are the scope's of the moment.
        if self.in_eval_lineage {
            return None;
        }
        let mut keys: Vec<Symbol> = Vec::new();
        let mut site = 0u64;
        for plan in self.code.sub_decl_plans.iter().filter(|p| p.name == name) {
            let [key] = plan.compiled_routine_keys[..] else {
                return None;
            };
            if !plan.multi {
                return None;
            }
            if !keys.contains(&key) {
                keys.push(key);
                site = site.wrapping_mul(FOLD).wrapping_add(plan.site.0);
            }
        }
        let mut declared = 0;
        for stmt in body {
            if let Stmt::SubDecl {
                name: own,
                param_defs,
                ..
            } = stmt
                && *own == name
            {
                // The ranking and the winners change with the type a capture
                // (`::T`, a role's `T`) stands for.
                if param_defs.iter().any(|pd| self.typed_by_capture(pd)) {
                    return None;
                }
                declared += 1;
            }
        }
        // Two candidates with one body and signature are an ambiguity the
        // registry path reports.
        if keys.len() != declared {
            return None;
        }
        let mut package = None;
        // The declaration sites join the identity: the same candidates
        // elsewhere can extend another outer family.
        let mut fingerprint = site;
        for key in &keys {
            if self.registers_its_activation(key) {
                return None;
            }
            let cf = self.compiled_functions.get(key)?;
            package = Some(Symbol::intern(&cf.package));
            fingerprint = fingerprint.wrapping_mul(FOLD).wrapping_add(cf.fingerprint);
        }
        let family = FrameLexicalRef {
            name,
            package: package?,
            fingerprint,
        };
        Some((family, keys))
    }

    /// Whether a type of the parameter `pd` names a type capture.
    // Cost: O(n), n = the parameter's type words, its subsignature included.
    fn typed_by_capture(&self, pd: &crate::ast::ParamDef) -> bool {
        pd.type_capture.is_some()
            || pd.type_constraint.as_deref().is_some_and(|ty| {
                ty.split(|c: char| !(c.is_alphanumeric() || matches!(c, '_' | '-' | '\'')))
                    .any(|word| self.names_type_capture(word))
            })
            || pd
                .sub_signature
                .iter()
                .flatten()
                .any(|inner| self.typed_by_capture(inner))
    }

    /// Whether the routine compiled under `key` needs a registration of its
    /// own for each activation of this body, which a frame lexical never gets.
    // Cost: O(n), n = ops of the routine and the closures in it.
    pub(super) fn registers_its_activation(&self, key: &Symbol) -> bool {
        let Some(cf) = self.compiled_functions.get(key) else {
            return true;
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
        stateful || reads_outer || calls_rule
    }
}

/// Multiplier of the fold that joins the candidates' fingerprints (odd, so
/// no step loses bits).
const FOLD: u64 = 0x9E37_79B9_7F4A_7C15;
