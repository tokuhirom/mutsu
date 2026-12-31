//! A scope's `proto` declarations: their registration, and its hoisting to
//! the scope's entry (#20907).
//!
//! A `proto` is a compile-time declaration in rakudo: its family, with every
//! `multi` candidate of the scope, exists from the scope's entry. The
//! scope's `multi`s are hoisted there (`hoist_sub_decls`); its `proto` is
//! hoisted ahead of them, since registering a `proto` clears the family's
//! stale candidates (`register_proto_decl`). Its in-sequence compile then
//! emits nothing.

use super::*;

impl Compiler {
    /// Compile `stmt`, a `Stmt::ProtoDecl`: its plan, its body when it has
    /// one of its own, and the `RegisterDecl` that registers it.
    // Cost: O(s), s = the size of the declaration.
    pub(super) fn compile_proto_decl(&mut self, stmt: &Stmt) {
        self.compile_proto_decl_in(stmt, self.decl_scope_depth > 0);
    }

    /// [`Self::compile_proto_decl`], told whether a block below the unit's top
    /// level declares the proto: the body of a `for` or a `while` pushes no
    /// block scope when it runs, so the registration has to be told.
    // Cost: as `compile_proto_decl`.
    fn compile_proto_decl_in(&mut self, stmt: &Stmt, nested: bool) {
        let Stmt::ProtoDecl {
            name,
            params,
            param_defs,
            return_type,
            body,
            is_method,
            custom_traits,
            trait_args,
            ..
        } = stmt
        else {
            return;
        };
        self.note_operator_decl(name.as_str());
        // ADR-19656: a `proto` makes the name a dispatcher, not one
        // body a forward call could link to.
        self.trir_forward_declare(*name, None);
        // A `proto` declared inside a routine/closure BODY is lexical to
        // that body and shadows an outer routine of the same name rather
        // than redeclaring it. The registry is keyed by `Package::name`,
        // so registration cannot tell the two apart on its own — mark the
        // plan the same way `hoist_sub_decls` marks a body-local
        // `SubDecl`. (A bare block needs no marker: `block_scope_depth`
        // is already non-zero while its body runs.) The marker is
        // internal, so the `trait_mod:<is>` loop in
        // `exec_register_proto_sub_op` skips it like every other `__`
        // trait.
        let body_local =
            (self.in_lexical_scope || nested) && !self.lexical_dup_routines.contains(name.as_str());
        let arguments = self.compile_proto_trait_args(custom_traits, trait_args);
        let pass = crate::ast::DeclPass {
            lexical_hoist: body_local,
            ..Default::default()
        };
        let idx = self.code.add_proto_decl_plan(stmt, arguments, pass);
        // A trivial proto body (empty, or a bare `{*}`) dispatches
        // implicitly and has no candidate body of its own to compile
        // (mirrors `vm_resolve_trivial_proto_candidate`'s gate). A
        // `proto method`/`proto submethod` never installs at the
        // package level (Phase D territory) and compiles no body here
        // either — see `CompiledProtoDeclPlan::is_method`.
        let significant: Vec<&Stmt> = body.iter().filter(|s| !s.is_marker()).collect();
        let trivial = significant.is_empty()
            || (significant.len() == 1 && matches!(significant[0], Stmt::Expr(Expr::Whatever)));
        if !*is_method && !trivial {
            let compiled_routine_key = self.compile_sub_body(
                name.as_str(),
                params,
                param_defs,
                return_type.as_ref(),
                body,
                false,
                None,
                false,
                false,
                false,
                false,
            );
            self.code
                .set_proto_decl_compiled_routine_key(idx, compiled_routine_key);
        } else if !*is_method {
            self.note_proto_signature_captures(name.as_str(), param_defs);
        }
        self.code.emit(OpCode::RegisterDecl(idx));
    }

    /// A proto with no body of its own still runs its signature's `where`
    /// clauses and defaults against this scope's variables when it gates a
    /// call. Nothing compiles a routine body that would tell this scope
    /// which of its variables those chunks read and write, so tell it here,
    /// as a named sub's compiled body does: a variable the signature writes
    /// is boxed at its declaration, so the write outlives the dispatcher's
    /// rollback of the binding scope (#22981).
    // Cost: O(c * f), c = chunks in the signature, f = free names per chunk.
    fn note_proto_signature_captures(&mut self, name: &str, param_defs: &[crate::ast::ParamDef]) {
        self.attach_param_chunks(param_defs, name);
        let mut bound: Vec<String> = Vec::new();
        Self::collect_signature_bound_names(param_defs, &mut bound);
        let mut reads: Vec<(Symbol, bool)> = Vec::new();
        Self::collect_param_chunk_reads(param_defs, &mut reads);
        reads.retain(|(sym, _)| {
            !sym.with_str(|name| name == "_" || bound.iter().any(|b| b == name))
        });
        if reads.is_empty() {
            return;
        }
        let written: Vec<Symbol> = reads.iter().filter(|(_, w)| *w).map(|(s, _)| *s).collect();
        let free: Vec<Symbol> = reads.iter().map(|(s, _)| *s).collect();
        if !written.is_empty() {
            self.code.named_sub_captures.push((written, Vec::new()));
        }
        self.code.nested_routine_free_reads.push(free);
    }

    /// Register, at the entry of the scope whose statements are `stmts`,
    /// each plain `proto` sub it declares, ahead of the `multi`s
    /// `hoist_sub_decls` registers there. A `proto method` (the method
    /// table's), an `our proto` or one with an `our multi` (the package's
    /// candidates are checked against it in sequence) and one with traits (a user trait may
    /// need a type the scope declares later) keep their in-sequence
    /// registration.
    // Cost: O(n * q + p), n = `stmts`, q = their `proto`s, p = the size of
    // the protos hoisted.
    pub(super) fn hoist_protos(&mut self, stmts: &[Stmt], nested: bool) {
        for stmt in stmts {
            if let Some(key) = Self::hoistable_proto_key(stmt)
                && !Self::scope_has_our_candidate(stmts, key.0)
                // A `for` hoists its body twice, before the loop's own setup
                // and in it: registering the proto again would clear the
                // candidates registered in between.
                && !self.hoisted_protos.contains(&key)
            {
                self.compile_proto_decl_in(stmt, nested);
                self.hoisted_protos.push(key);
            }
        }
    }

    /// Whether `stmts` declare an `our multi` candidate of `name`: it
    /// installs in the package, which the `proto` it is checked against
    /// must reach in sequence, so that `proto` is not hoisted.
    // Cost: O(n), n = `stmts`.
    fn scope_has_our_candidate(stmts: &[Stmt], name: crate::symbol::Symbol) -> bool {
        stmts.iter().any(|stmt| {
            matches!(stmt, Stmt::SubDecl {
                name: candidate,
                scope: crate::ast::SubScope::Our,
                ..
            } if *candidate == name)
        })
    }

    /// Whether `stmt`, a `proto` reached in sequence, was registered at its
    /// scope's entry (`hoist_protos`); takes it off the list.
    // Cost: O(h), h = the protos hoisted and not yet reached.
    pub(super) fn take_hoisted_proto(&mut self, stmt: &Stmt) -> bool {
        let Some(key) = Self::hoistable_proto_key(stmt) else {
            return false;
        };
        match self
            .hoisted_protos
            .iter()
            .rposition(|hoisted| *hoisted == key)
        {
            Some(at) => {
                self.hoisted_protos.remove(at);
                true
            }
            None => false,
        }
    }

    /// The key of `stmt` when it is a `proto` `hoist_protos` hoists: its
    /// name and where its name was written.
    // Cost: O(1).
    fn hoistable_proto_key(stmt: &Stmt) -> Option<(crate::symbol::Symbol, u32, u32)> {
        match stmt {
            Stmt::ProtoDecl {
                name,
                spans: Some(spans),
                is_method: false,
                is_our: false,
                custom_traits,
                ..
            } if custom_traits.is_empty() => Some((*name, spans.name.from, spans.name.to)),
            _ => None,
        }
    }
}
