//! What a method body tells the frame that declares it about that frame's
//! lexicals: which ones the body reads, writes or rebinds by name.
//!
//! A method has no runtime closure-creation op: it is installed into its
//! type's method table at registration and later reads and writes the
//! declaring frame's lexicals by name. The declaring frame learns about them
//! only through this hand-off, done once per body. A name the method writes
//! is boxed into a shared cell at its declaration, so the method's by-name
//! store and the frame's own slot read alias one container (#15782,
//! ADR-16595).
//!
//! A class or role method hands its main-pass compile over
//! ([`Compiler::compile_method_body`]). An `augment`ed method is compiled
//! only when it is first called, from the stashed AST, so the `augment`
//! statement runs an analysis compile of each method body for the same
//! hand-off ([`Compiler::note_augment_method_captures`], #19795).

use super::*;

impl Compiler {
    /// Hand `cc`, the compiled body of a method declared in this frame, to
    /// the frame: box what it writes or rebinds, and record what it reads.
    /// `effective_param_defs` is the body's effective signature, whose
    /// defaults and `where` clauses are evaluated against this frame too.
    // Cost: O(n), n = free variables of `cc` and names its signature reads.
    pub(super) fn bubble_method_body_captures(
        &mut self,
        cc: &CompiledCode,
        effective_param_defs: &[crate::ast::ParamDef],
    ) {
        // ADR-0032 D2: bubble this method body's container-capture edges
        // (recorded in `cc.container_ref_capture_syms` by D1, during the
        // method's own independent compile) to `self` -- the enclosing frame
        // at the declaration site -- exactly like a nested named sub or
        // closure literal. The method compiler is a fresh `Compiler::new()`
        // with no access to `self.local_map` (design decision 2), so this
        // bubbling is the only place a captured outer scalar's owning frame
        // can be told to box it at its declaration. Only WHICH names are
        // captured matters here, not which CompiledCode object executes.
        if !cc.container_ref_capture_syms.is_empty() {
            let syms = cc.container_ref_capture_syms.clone();
            self.bubble_container_ref_capture_syms(&syms);
        }

        // The body's outer-lexical WRITES. `free_var_writes` & friends are
        // computed by `CompiledCode::compute_free_vars`, which partitions
        // names purely by whether the compiled body owns them as locals -- a
        // fact of the body itself, not of the enclosing compiler's scope -- so
        // a scope-blind method compiler yields the right set.
        //
        // The declaring frame boxes what the method writes, so a code object
        // of the method (a `my method` value, `.^find_method`) and a method
        // run on another thread write the same cell (#15782, ADR-16595).
        let boxed: Vec<Symbol> = cc
            .free_var_writes
            .iter()
            .filter(|sym| sym.with_str(crate::env::is_plain_user_lexical))
            .copied()
            .collect();
        if !boxed.is_empty() {
            self.bubble_container_ref_capture_syms(&boxed);
        }

        // A method that REBINDS an outer lexical (`method set { $list := ... }`)
        // needs the declaring frame to box it in a binding cell at its
        // declaration, so the rebind reaches sibling methods and the frame.
        if !cc.free_var_rebinds.is_empty() {
            for sym in &cc.free_var_rebinds {
                self.code.note_rebound_name(&sym.resolve());
            }
            self.code
                .named_sub_captures
                .push((cc.free_var_rebinds.clone(), Vec::new()));
        }

        // ...and this body's outer-lexical READS, into the enclosing frame's
        // ordinary closure-capture channel. Like a nested named `sub`
        // (`compile_sub_body_with_deprecation`'s twin push) and unlike a
        // nested anonymous closure, a method never reaches
        // `closure_compiled_codes`, so the enclosing scope's own
        // `compute_free_vars` scan would otherwise never learn that this body
        // references an outer lexical. Without this, `my $l = 42; my &blk = {
        // my class C { method go() { $l } }; C.new.go }; blk()` snapshots a
        // closure env with no `$l` in it and the method reads `Any` (see
        // `news/2026-08/class-method-in-block-free-var-capture.md`).
        if !cc.free_var_syms.is_empty() {
            self.code
                .nested_routine_free_reads
                .push(cc.free_var_syms.clone());
        }
        // A parameter's DEFAULT VALUE (`method go($x = $l) {...}`) is a second,
        // distinct capture site: it is evaluated from the `ParamDef` AST at
        // call time and never appears in `cc`'s ops at all, so the fold above
        // cannot see it. Same for a `where` constraint. Harvest both the same
        // way the attribute-default side does
        // (`bubble_decl_time_free_reads`).
        let param_default_reads = self.decl_time_param_free_var_syms(effective_param_defs);
        self.bubble_decl_time_free_reads(param_default_reads);
    }

    /// The `augment` half of [`Self::bubble_method_body_captures`]: the
    /// methods an `augment class NAME { ... }` statement adds are registered
    /// from the stashed AST and compiled on their first call
    /// (`Interpreter::compile_method_def_in_place_with_dist`), so nothing
    /// told this frame which of its lexicals they write. Without the cell, a
    /// method's `$n = 42` stored into its own frame's env and the declaring
    /// frame's `$n` kept its old value (#19795). This compiles each method
    /// body the way that call-time compile does, for its free variables only.
    // Cost: O(b), b = total size of the augment body's method bodies.
    pub(super) fn note_augment_method_captures(&mut self, package_name: &str, body: &[Stmt]) {
        for stmt in crate::ast::scope_members(body) {
            let Stmt::MethodDecl {
                param_defs,
                body: method_body,
                is_rw,
                is_raw,
                ..
            } = stmt
            else {
                continue;
            };
            // A signature-less body reading a bare `@_` is installed as the
            // die-only placeholder body, which captures nothing.
            if param_defs.is_empty()
                && crate::method_signature_shared::auto_signature_uses(method_body).0
            {
                continue;
            }
            let effective_param_defs =
                crate::method_signature_shared::effective_method_param_defs(param_defs, false);
            let mut method_params: Vec<String> = ["self", "__ANON_STATE#", "?CLASS", "?ROLE"]
                .iter()
                .map(|s| s.to_string())
                .collect();
            method_params.extend(effective_param_defs.iter().map(|p| p.name.clone()));
            let mut method_compiler = Compiler::new();
            method_compiler.set_current_package(package_name.to_string());
            method_compiler.current_distribution = self.current_distribution.clone();
            method_compiler.lexically_in_method = true;
            let cc = method_compiler.compile_routine_closure_body(
                &method_params,
                &effective_param_defs,
                method_body,
                *is_rw || *is_raw,
            );
            self.bubble_method_body_captures(&cc, &effective_param_defs);
        }
    }
}
