//! Proving which routine a forward `CallGen` site names (ADR-19656).
//!
//! A TRIR body is compiled where its routine is declared, so a call to a
//! routine declared later in the same block is a `CallGen` (`trir/forward.rs`
//! has the run-time half). Each lexical scope collects two things while it
//! is compiled:
//!
//! - the routine names it declares, and whether each is ONE plain `my sub`
//!   with a TRIR chunk (anything else: a second declaration, a `multi`, an
//!   `our` sub, a `proto`, a method, a `&name` variable);
//! - the `CallGen` sites of the routines it declares, still unresolved.
//!
//! When the scope closes, every name it declares is final, so each pending
//! site either names a routine of this scope (the proof holds when that is a
//! linkable `my sub` of the call's arity, and is dropped otherwise) or is
//! handed to the enclosing scope, where the lexical lookup continues. A site
//! still pending when the outermost scope of this compile closes is dropped:
//! it names something no scope of this compile declares (a builtin, an
//! import, a package routine), whose resolution stays the keyed `CallGen`
//! link's business.

use std::collections::HashMap;
use std::sync::Arc;

use super::Compiler;
use crate::symbol::Symbol;
use crate::trir_ir::TrChunk;

/// What one scope declares under one routine name.
#[derive(Debug, Clone, Copy)]
enum FwdDecl {
    /// Exactly one plain `my sub` with a TRIR chunk, by its positional arity
    /// and body fingerprint.
    Linkable { arity: usize, fingerprint: u64 },
    /// Anything else: the name is declared here, so the lookup stops, but no
    /// single chunk stands for it.
    Other,
}

/// A `CallGen` site still waiting for the scope that declares its name.
#[derive(Debug, Clone)]
struct FwdSite {
    chunk: Arc<TrChunk>,
    site: u32,
}

/// One lexical scope's share of the forward-link proof.
#[derive(Debug, Default, Clone)]
pub(crate) struct TrirForwardScope {
    decls: HashMap<Symbol, FwdDecl>,
    pending: Vec<FwdSite>,
}

impl Compiler {
    /// Note that the current scope declares the routine `name`. `linkable`
    /// carries the chunk-bearing body of a plain, single `my sub`; `None`
    /// declares the name without one.
    // Cost: O(1).
    pub(super) fn trir_forward_declare(&mut self, name: Symbol, linkable: Option<(usize, u64)>) {
        let decl = match linkable {
            Some((arity, fingerprint)) => FwdDecl::Linkable { arity, fingerprint },
            None => FwdDecl::Other,
        };
        self.trir_forward
            .decls
            .entry(name)
            .and_modify(|d| *d = FwdDecl::Other)
            .or_insert(decl);
    }

    /// Note a `sub` declaration of the current scope. `plain` is a single
    /// `my`-scoped, non-`multi` signature; it is linkable when it compiled to
    /// exactly one body with a TRIR chunk.
    // Cost: O(1).
    pub(super) fn trir_forward_declare_sub(&mut self, name: Symbol, plain: bool, keys: &[Symbol]) {
        let linkable = match keys {
            [key] if plain => self.compiled_functions.get(key).and_then(|cf| {
                let chunk = cf.trir.as_ref()?;
                Some((chunk.params.len(), cf.fingerprint))
            }),
            _ => None,
        };
        self.trir_forward_declare(name, linkable);
    }

    /// Queue the `CallGen` sites of a chunk just compiled in the current
    /// scope. A name the routine declares itself (a frame-lexical sub it
    /// inlines) or a qualified one is not looked up lexically here.
    // Cost: O(c), c = the chunk's call sites.
    pub(super) fn trir_forward_queue(&mut self, chunk: &Arc<TrChunk>, own: &[Symbol]) {
        for (i, call) in chunk.calls.iter().enumerate() {
            if !matches!(call.callee, crate::trir_ir::TrCallee::Generic)
                || own.contains(&call.name)
                || crate::qualified::is_qualified(call.name)
            {
                continue;
            }
            self.trir_forward.pending.push(FwdSite {
                chunk: chunk.clone(),
                site: i as u32,
            });
        }
    }

    /// Enter a scope: the returned record is the enclosing scope's, handed
    /// back to [`Self::trir_forward_exit`].
    // Cost: O(1).
    pub(super) fn trir_forward_enter(&mut self) -> TrirForwardScope {
        std::mem::take(&mut self.trir_forward)
    }

    /// Leave a scope. A scope that does not own its declarations (an inlined
    /// synthetic block) passes everything to the enclosing one unchanged;
    /// any other settles the sites that name its routines and passes the
    /// rest on.
    // Cost: O(p + d), p = pending sites, d = names declared in the scope.
    pub(super) fn trir_forward_exit(&mut self, outer: TrirForwardScope, owns_decls: bool) {
        let inner = std::mem::replace(&mut self.trir_forward, outer);
        if !owns_decls {
            for (name, decl) in inner.decls {
                self.trir_forward
                    .decls
                    .entry(name)
                    .and_modify(|d| *d = FwdDecl::Other)
                    .or_insert(decl);
            }
            self.trir_forward.pending.extend(inner.pending);
            return;
        }
        for site in Self::trir_forward_settle(inner) {
            self.trir_forward.pending.push(site);
        }
    }

    /// Settle the outermost scope of this compile: what it does not declare
    /// is not resolved by any scope of this compile.
    // Cost: O(p + d), p = pending sites, d = names declared in the scope.
    pub(super) fn trir_forward_finish(&mut self) {
        let _unresolved = Self::trir_forward_settle(std::mem::take(&mut self.trir_forward));
    }

    /// Settle a routine body's own top scope, compiled by `child`, and
    /// continue the lookup of what it does not declare in the current scope,
    /// the one the routine is declared in.
    // Cost: O(p + d), p = pending sites, d = names the body declares.
    pub(super) fn trir_forward_hand_up(&mut self, child: &mut Compiler) {
        let unresolved = Self::trir_forward_settle(std::mem::take(&mut child.trir_forward));
        self.trir_forward.pending.extend(unresolved);
    }

    /// Record the proof on every site whose name `scope` declares as one
    /// linkable routine of the call's arity, and answer the sites whose name
    /// it does not declare.
    // Cost: O(p), p = pending sites.
    fn trir_forward_settle(scope: TrirForwardScope) -> Vec<FwdSite> {
        let mut unresolved = Vec::new();
        for site in scope.pending {
            let call = &site.chunk.calls[site.site as usize];
            match scope.decls.get(&call.name) {
                None => unresolved.push(site),
                Some(FwdDecl::Linkable { arity, fingerprint }) if *arity == call.args.len() => {
                    call.forward.set_target(*fingerprint);
                }
                Some(_) => {}
            }
        }
        unresolved
    }
}
