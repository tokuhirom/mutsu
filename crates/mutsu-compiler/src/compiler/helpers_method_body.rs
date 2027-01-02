//! Main-pass method-body compilation (ADR-0019 D3-8a).
//!
//! Every class/role method body is compiled once here, at main-pass compile
//! time, mirroring the registration-time throwaway compile
//! (`Interpreter::compile_method_def_in_place_with_dist`,
//! `src/runtime/accessors_resolve.rs`) bit-for-bit — see the design doc
//! (`todo/deep/adr0019-d3-8-method-body-main-pass-compilation.md`) decision 2.
//! D3-8a is purely additive: the resulting [`crate::symbol::Symbol`] key is
//! stashed on [`crate::opcode::CompiledMethodDecl::compiled_routine_key`] but
//! nothing reads it yet — that is the D3-8b/c registration cutover.

use super::*;

/// The key [`Compiler::compile_method_body`] files a method body under, for
/// the `package_name::method_name` whose effective signature is `param_defs`.
/// Registration recomputes it to find a `proto method` body the main pass
/// compiled, which no declaration plan carries a key for.
// Cost: O(n), n = size of the signature and body.
pub fn method_body_key(
    package_name: &str,
    method_name: &str,
    param_defs: &[crate::ast::ParamDef],
    body: &[Stmt],
) -> Symbol {
    let effective_param_defs =
        crate::method_signature_shared::effective_method_param_defs(param_defs, false);
    let effective_params: Vec<String> = effective_param_defs
        .iter()
        .map(|p| p.name.clone())
        .collect();
    let arity = effective_param_defs
        .iter()
        .filter(|p| !p.named && (!p.slurpy || p.name == "_capture"))
        .count();
    let fingerprint =
        crate::ast::function_body_fingerprint(&effective_params, &effective_param_defs, body);
    Symbol::intern(&format!(
        "{package_name}::{method_name}!m/{arity}#{fingerprint:x}"
    ))
}

impl Compiler {
    /// Compile one class/role method/submethod body to bytecode at main-pass
    /// compile time, keyed into `self.compiled_functions` exactly like a
    /// `sub`'s body (`compile_sub_body`). Returns `None` only if... it never
    /// does today (every static-name declaration compiles); callers guard
    /// the computed-name case themselves by not calling this at all.
    ///
    /// `is_hidden` gates the implicit `%_` as the class-body method walker
    /// (`class_body_method_decl`) does; the role-body walker
    /// (`role_body_method_decl`) always passes `false`. Callers must pass the
    /// value their registration counterpart would use, or the parity guarantee
    /// (design decision 2) breaks.
    #[allow(clippy::too_many_arguments)]
    pub fn compile_method_body(
        &mut self,
        package_name: &str,
        lexical_type_name: Option<&str>,
        lexical_type_short_name: Option<&str>,
        method_name: &str,
        param_defs: &[crate::ast::ParamDef],
        body: &[Stmt],
        is_hidden: bool,
        is_rw: bool,
        return_type: Option<&String>,
        decl_line: Option<i64>,
    ) -> Option<Symbol> {
        let outer_line = self.last_source_line;
        self.last_source_line = decl_line.or(outer_line);
        self.attach_param_chunks_in_package(param_defs, Some(package_name), method_name);
        self.last_source_line = outer_line;
        let mut effective_param_defs =
            crate::method_signature_shared::effective_method_param_defs(param_defs, is_hidden);
        self.pin_own_native_named_params(effective_param_defs.iter_mut());
        let effective_params: Vec<String> = effective_param_defs
            .iter()
            .map(|p| p.name.clone())
            .collect();

        // Seeded exactly like `compile_method_def_in_place_with_dist`: a bare
        // `Compiler::new()` (deliberately NOT inheriting this (the main-pass)
        // compiler's enclosing scopes/outer_code_var_names — design
        // decision 2), the declaring package, the enclosing distribution, and
        // `lexically_in_method` for the implicit `%_`/`@_` lexicals.
        let mut method_compiler = Compiler::new();
        self.nest_static_info(&mut method_compiler, method_name);
        method_compiler.static_vessel = true;
        // The fold state alone IS shared: it is per compilation unit, and a
        // literal folded in a method body must trigger the unit's refold pass
        // when the unit also `use`s a module or declares an operator (an
        // imported `infix:<**>` must reach `method m { 2 ** 3 }`, #9944).
        method_compiler.fold_ctx = std::sync::Arc::clone(&self.fold_ctx);
        method_compiler.fold_root = false;
        // So does the unit's `use` record: a `use` inside a method body is a
        // BEGIN-time load for the whole unit (GH-8201), which is how a module
        // reachable only through a method (CSS::Module's
        // `AtFontFace.module`) still gets its classes registered.
        method_compiler.unit_use_ctx = std::sync::Arc::clone(&self.unit_use_ctx);
        // Which scalars the body rebinds is scanned over the method's own body:
        // the method compiler sees no enclosing scope's verdicts (design
        // decision 2), so only its own declarations are asked about, and only
        // its body (and the closures in it) can rebind them. Left unscanned,
        // no `my $x := 5` or readonly `if`/`with` pointy parameter of a method
        // was ever readonly (ADR-19693 D2, #20922).
        method_compiler.rebound_scalars =
            std::sync::Arc::new(super::rebound_scalars::rebound_scalars(body));
        method_compiler.unit_writes = std::sync::Arc::clone(&self.unit_writes);
        method_compiler.set_current_package(package_name.to_string());
        method_compiler.current_distribution = self.current_distribution.clone();
        method_compiler.eval_caller_vars = self.eval_caller_vars.clone();
        method_compiler.lexically_in_method = true;
        method_compiler.wraps_method_body = true;
        // A `sub` nested in a role's method runs in the composition scope of the
        // method that declares it (`composition_scope_of`).
        method_compiler.in_role_code = self.in_role_code;
        // A method declared in a fatal scope fatalizes its call results, and
        // so does one whose own body holds `use fatal` anywhere (#19910).
        method_compiler.fatalize_calls = self.fatalize_active();
        method_compiler.enter_fatal_scope(body);
        method_compiler.static_class_hidden = is_hidden;
        // A method sees the routines the `use`s around its class declaration
        // bound (ADR-8751).
        method_compiler.lexical_import_chain = self.lexical_import_chain.clone();
        method_compiler.import_region_chain = self.import_region_chain.clone();
        self.hand_down_import_hiders(&mut method_compiler);
        self.inherit_deferred_unit_sets(&mut method_compiler);
        self.inherit_my_over_our(&mut method_compiler);
        method_compiler.hoisted_from_names = std::rc::Rc::clone(&self.next_method_eval_names);
        let block_names = std::mem::take(&mut self.next_method_block_names);
        method_compiler.mean_block_variables(&block_names);
        // A term of the block is read by name, as one around the type is.
        let term = |name: &String| crate::term_names::term_spelling(name).map(str::to_string);
        let terms = self.next_method_eval_names.iter().filter_map(term);
        method_compiler.enclosing_sigilless.extend(terms);
        self.hand_down_routine_scoped_names(&mut method_compiler);
        // The block the method was hoisted from is nearer than a routine
        // around the class.
        method_compiler
            .routine_scoped_names
            .retain(|name| !block_names.contains(name));
        method_compiler.body_block_names = block_names;
        // Only the enclosing `my &k` Callable containers are handed down (not the
        // whole scope chain, design decision 2): `&k = ...` in a method body
        // must assign through the outer container rather than being rejected as
        // an assignment to a routine name.
        method_compiler.enclosing_local_names.extend(
            self.local_map
                .keys()
                .chain(self.enclosing_local_names.iter())
                .filter(|n| n.starts_with('&'))
                .cloned(),
        );
        // ...and the same `&`-lexicals as `outer_code_var_names`, exactly as a
        // nested named sub gets them, so `compute_free_vars` records a `&k`
        // read (`GetCodeVar("k")`, a bare `k()`) as a free variable and the
        // declared-method capture closes over the enclosing `my &k` instead of
        // resolving the name against whichever frame calls the method (#11046).
        self.inherit_outer_code_var_names(&mut method_compiler);
        let code_vars = self.next_method_eval_names.iter();
        method_compiler
            .code
            .outer_code_var_names
            .extend(code_vars.filter(|name| name.starts_with('&')).cloned());
        // A routine of the block or routine body around the type is that
        // scope's `&name` binding for the method, as for a closure there.
        method_compiler.enclosing_lexsubs = self.lexsubs_for_methods();
        method_compiler.seed_enclosing_lexsubs(std::mem::take(&mut self.next_method_block_subs));
        method_compiler
            .lexical_rules
            .clone_from(&self.lexical_rules);
        method_compiler.outer_routine_names = self.routine_names_here();
        Self::note_param_chunk_lexsubs(&mut method_compiler, param_defs);
        // An enclosing `my &infix:<op>` is the operator a method body's `op`
        // resolves to (#22172).
        method_compiler.lexical_infix_ops = self.lexical_infix_ops.clone();
        // A sigilless binding of the enclosing routine (`sub mk(\t) { role {
        // method of { t } } }`, `my \x`) is a lexical the method closes over.
        // Handing the names down makes the method compile a bare `t` as the
        // by-name read `compute_free_vars` captures (as the same name does for
        // a nested closure), instead of a `GetBareWord` that finds no binding
        // and degrades to the string "t" (#11804).
        method_compiler.enclosing_sigilless.extend(
            self.sigilless_locals
                .iter()
                .chain(self.enclosing_sigilless.iter())
                .filter(|name| !self.type_body_declares_term(name))
                .cloned(),
        );
        // An `our \x` of a body around the method hides such a binding (#25204).
        // One that hides none is found by its name.
        method_compiler.seed_constants_over_terms(&self.constants_over_terms());
        // A `use`d constant among them names what it holds: `Pointer[uint8]` is
        // a type in a method body as it is in a sub's (#23363).
        self.inherit_imported_terms(&mut method_compiler);
        // So is a `my constant` of the enclosing scope, which lives in a slot
        // under its term key (`\C`): read by name, it is in the method's
        // declaration-time capture, and outlives the scope (#14068).
        // A lexical type of the same name (`constant RIS = Int; my class RIS
        // { method me { RIS } }`) and the invocant (`constant self`) shadow
        // such a constant in the method.
        // And so does a term of a block the method was hoisted from.
        let block_terms = std::rc::Rc::clone(&self.next_method_eval_names);
        let shadows = |name: &&str| {
            *name == "self"
                || block_terms
                    .iter()
                    .any(|key| crate::term_names::term_spelling(key) == Some(*name))
                || self.lexical_types_in_scope.contains(*name)
                || lexical_type_name.is_some_and(|n| n == *name)
                || lexical_type_short_name.is_some_and(|n| n == *name)
        };
        // Only a constant still in scope: `local_map` keeps the slots of
        // blocks that already closed (`module N { constant Foo = 5 }` before
        // the class), whose by-name read in the method found no binding and
        // answered Nil (#22972).
        let in_scope = |key: &&String| {
            self.local_scopes
                .iter()
                .chain(self.enclosing_scopes.iter())
                .any(|frame| frame.contains_key(key.as_str()))
        };
        method_compiler.enclosing_sigilless.extend(
            self.local_map.keys().filter(in_scope).filter_map(|key| {
                key.strip_prefix(crate::term_names::TERM_PREFIX)
                    .filter(|name| !name.is_empty())
                    .filter(|name| !shadows(name) && !self.type_body_declares_term(name))
                    .map(str::to_string)
            }),
        );
        // The type body's own `my \s` is a lexical of its methods too.
        if let Some(body) = &self.type_body_scope {
            method_compiler
                .enclosing_sigilless
                .extend(body.future_sigilless().map(str::to_string));
        }
        // A constant whose value is known is that value in the method, as it is
        // in a sub, and one of a scope further out is read by its term key.
        method_compiler.seed_own_native_named_types(&self.own_native_named_types());
        method_compiler.outer_constant_values = self.visible_constant_values();
        method_compiler
            .outer_constant_values
            .retain(|name, _| !shadows(&name.as_str()));
        method_compiler.enclosing_term_constants.extend(
            self.enclosing_term_constants
                .iter()
                .filter(|name| !shadows(&name.as_str()) && !self.type_body_declares_term(name))
                .cloned(),
        );
        method_compiler.class_body_static_code_vars = self.class_body_static_code_vars.clone();
        method_compiler.native_attributes = std::sync::Arc::clone(&self.native_attributes);
        method_compiler.class_body_our_code_vars = self.class_body_our_code_vars.clone();
        method_compiler.variables_pragma = self.variables_pragma;
        // A `my class NAME` shadowing an outer `constant NAME` is what a bare
        // `NAME` in its own methods means too (#11517).
        method_compiler.lexical_type_shadows = self.lexical_type_shadows.clone();
        method_compiler.types_over_terms = self.types_over_terms.clone();
        // So is every lexical type of an enclosing scope: the method reads it
        // by name, which puts it in its declaration-time capture (#13014).
        method_compiler
            .lexical_type_shadows
            .extend(self.lexical_types_in_scope.iter().cloned());
        method_compiler.lexical_types_in_scope = self.lexical_types_in_scope.clone();
        // A block-declared lexical type -- the method's own class included --
        // is read by its type-only key, as from a closure body (#17711): the
        // bare key is also a same-named scalar's (`my $R; my class R { method
        // r { $R } }`), which the declaration-time capture must keep (#18327).
        self.inherit_block_lexical_types(&mut method_compiler);
        self.inherit_enclosing_enum_keys(&mut method_compiler);
        if let Some(name) = lexical_type_name {
            method_compiler.seed_lexical_type_name(name);
        }
        if let Some(name) = lexical_type_short_name {
            method_compiler.seed_lexical_type_name(name);
        }
        // The method's own lexical class, even a file-scope one, is read by
        // its type-only key too: the declaration-time capture binds that key
        // to the class, so a caller in another unit resolves it all the same,
        // and a file-scope `my $R` keeps the bare key (#18673).
        for name in [lexical_type_name, lexical_type_short_name]
            .into_iter()
            .flatten()
            .filter(|name| !crate::qualified::is_qualified_str(name))
        {
            let sym = crate::symbol::Symbol::intern(name);
            if !method_compiler.enclosing_lexical_types.contains(&sym) {
                method_compiler.enclosing_lexical_types.push(sym);
            }
        }
        // A role method's body sits inside the role's parameter scope, so a
        // role parameter `&f` shadows any outer `sub f` for a bare `f()`.
        // The declaring scopes are handed down for `OUTER::`/`OUTERS::`
        // resolution (`lex_scope`): a method's own parameter or `my` can
        // shadow a file-scope lexical that `$OUTERS::x` names (#17003).
        method_compiler.enclosing_scopes = self.full_scope_chain();
        method_compiler.declaring_scopes = self.declaring_scopes.clone();
        method_compiler.type_body_subs = self.type_body_subs.clone();
        Self::note_param_chunks_naming_lexicals(&mut method_compiler, &effective_param_defs);
        if let Some(frame) = &self.role_param_scope {
            let mut frame = frame.clone();
            frame.no_block = true;
            method_compiler
                .enclosing_scopes
                .push(std::rc::Rc::new(frame));
        }
        method_compiler
            .enclosing_scopes
            .extend(self.type_body_scope.clone());
        method_compiler.enclosing_unit_root = self.unit_root_index();
        // The method's body is compiled one compiler further in.
        method_compiler.mark_scope_no_block();
        method_compiler.outer_write_names = std::sync::Arc::clone(&self.outer_write_names);
        method_compiler.role_type_param_names = self.role_type_param_names.clone();
        let mut method_params: Vec<String> = vec![
            "self".to_string(),
            "__ANON_STATE#".to_string(),
            "?CLASS".to_string(),
            "?ROLE".to_string(),
        ];
        method_params.extend(effective_params.iter().cloned());
        method_compiler.next_body_has_method_hash =
            crate::method_signature_shared::effective_method_param_defs(param_defs, is_hidden)
                .len()
                > param_defs.len();
        let mut cc = method_compiler.compile_method_closure_body(
            &method_params,
            &effective_param_defs,
            body,
            is_rw,
            return_type,
        );
        self.absorb_outer_captures(&cc);
        self.note_lexsub_origins(&mut cc);
        cc.exposes_named_slurpy =
            cc.may_observe_named_slurpy && crate::ast::slurpy_elems::exposes_implicit_named(body);
        cc.compute_may_capture_outer_vars();
        cc.compute_needs_env_sync();
        cc.written_packages = method_compiler.written_packages(&cc);
        Self::note_routine_scoped_free(&mut cc, &method_compiler.routine_scoped_names);
        // Declaration metadata, the same channel `compile_sub_body` and the
        // closure paths use: `Code.line` reads it back off the `MethodDef`'s
        // installed `compiled_code`, so no separate per-method line field is
        // needed anywhere between here and `.^lookup`.
        cc.source_line = decl_line;
        // ADR-12529 phase 3: a method of a class declared outside every routine
        // and closure body has the program scope as its lexical outer, as a
        // named sub there does. A role body is a scope between the two, so a
        // role method keeps resolving through its frame chain.
        cc.outer_is_unit = !(self.is_routine
            || self.lexically_in_routine
            || self.in_closure_body
            || self.in_role_body);
        // The class body's own declaration of a name the method writes or
        // rebinds takes a cell too (`compile_class_body_plan`).
        if let Some((writes, rebinds)) = &mut self.type_body_method_writes {
            for sym in &cc.free_var_writes {
                if !writes.contains(sym) {
                    writes.push(*sym);
                }
            }
            for sym in &cc.free_var_rebinds {
                if !rebinds.contains(sym) {
                    rebinds.push(*sym);
                }
            }
        }

        // Box what the body writes or rebinds in this, the declaring frame,
        // and record what it reads (`method_body_captures`).
        self.bubble_method_body_captures(&cc, &effective_param_defs);

        // Key shape follows C2 (design decision 5): a `!m` marker keeps
        // method keys disjoint from sub keys, and the fingerprint —
        // computed over the EFFECTIVE params/param_defs/body, matching what
        // registration actually installs — disambiguates same-named multi
        // candidates without needing the sub side's separate
        // signature-vs-fingerprint key scheme (each `CompiledMethodDecl`
        // already owns one key slot; there is no shared dispatch-table
        // lookup key to collide on).
        let arity = effective_param_defs
            .iter()
            .filter(|p| !p.named && (!p.slurpy || p.name == "_capture"))
            .count();
        let fingerprint =
            crate::ast::function_body_fingerprint(&effective_params, &effective_param_defs, body);
        let mut key_str = format!("{package_name}::{method_name}!m/{arity}#{fingerprint:x}");
        // The package of a role's method does not tell two lexical roles of
        // one name apart, and neither does the source text of the method when
        // each role declares its own `G` that the text names. Registration
        // finds a method by its position in the plan.
        if self.in_role_body && self.body_types_hold_symbols() {
            let taken = |key: &str| self.compiled_functions.contains_key(&Symbol::intern(key));
            let plain = key_str.clone();
            let mut n = 1;
            while taken(&key_str) {
                n += 1;
                key_str = format!("{plain}~{n}");
            }
        }

        // Merge any nested subs the method body declares into THIS (the
        // real, program-wide) compiler's table, applying the same
        // collision-rename + plan-key remap `compile_sub_body` uses for its
        // own nested declarations.
        let own_compiled_fns =
            self.import_compiled_functions(&mut cc, method_compiler.take_compiled_functions());

        cc.method_fatal_pragma = self.fatal_pragma_active;
        // ADR-21102 §2.1. The method compiler does not record its own
        // signature's captures and sigilless names the way a sub's does, so
        // a signature binding either (`method id(::T $x --> T)`) refuses the
        // cache outright.
        let binds_per_activation =
            crate::ast::ParamDef::any_binds_per_activation_name(&effective_param_defs);
        cc.return_spec_capture_free = return_type.is_some_and(|spec| {
            !binds_per_activation && method_compiler.return_spec_capture_free(spec)
        });
        cc.return_written_type = self.written_return_type(return_type);
        // The same question for each typed parameter's constraint. A
        // type-only parameter (`method m(Store)`) may name an enum value, not
        // a type, and keeps the per-call path.
        cc.param_types_capture_free = !binds_per_activation
            && effective_param_defs.iter().all(|pd| {
                pd.is_invocant
                    || pd.type_constraint.as_deref().is_none_or(|tc| {
                        !pd.is_type_only() && method_compiler.return_spec_capture_free(tc)
                    })
            });
        cc.package = Some(method_compiler.compile_time_package_sym());
        let mut cf = CompiledFunction {
            code: std::sync::Arc::new(cc),
            frame_needs_memo: Default::default(),
            positional_prologue_memo: Default::default(),
            source_file: None,
            params: method_params.into(),
            param_defs: effective_param_defs.into(),
            return_type: return_type.cloned(),
            return_spec_capture_free: false,
            return_spec_is_import: false,
            return_spec_cache: Default::default(),
            fingerprint,
            // A method always carries the synthetic prefix params, so this
            // is never a genuine empty signature.
            empty_sig: false,
            is_rw,
            is_raw: false,
            is_hidden_from_backtrace: false,
            uses_return_rw: crate::opcode::body_uses_return_rw(body),
            keeps_returned_proxy: super::compile_inputs::current_language_version_starts_with(
                "6.c",
            ),
            has_rw_positional_param: false,
            has_raw_positional_param: false,
            has_copy_positional_param: false,
            aggregate_positional_params: 0,
            is_cached: false,
            param_local_slots: None,
            params_fill_frame: false,
            has_inner_subs: false,
            inner_subs_are_closures: false,
            declares_inner_routines: false,
            captured_fatal_mode: self.fatal_pragma_active,
            named_call_plan: None,
            deprecated_info: None,
            trir: None,
            multi_trir: None,
            declared_locals: None,
            param_name_syms: Vec::new(),
            param_fast_types: Vec::new(),
            param_itemize_on_bind: Vec::new(),
            param_const_fills: Vec::new(),
            light_required_positionals: None,
            light_full_arity_only: false,
            return_fast_type: None,
            return_smiley: None,
            return_definite_const: None,
            block_phasers: crate::ast::block_phaser_stmts(body),
            package: package_name.to_string(),
            compiled_fns: (!own_compiled_fns.is_empty())
                .then(|| std::sync::Arc::new(own_compiled_fns)),
            memo_cache: std::sync::Arc::new(std::sync::Mutex::new(Vec::new())),
            package_sym_cache: std::sync::OnceLock::new(),
            source_file_sym_cache: std::sync::OnceLock::new(),
            package_routine_scoped_cache: std::sync::OnceLock::new(),
            outer_var_reads_cache: std::sync::OnceLock::new(),
            names_self_or_closes_cache: std::sync::OnceLock::new(),
        };
        cf.precompute_param_local_slots();
        cf.precompute_named_call_plan(crate::opcode::named_fast::named_fast_fill);
        cf.precompute_param_name_syms();
        cf.detect_inner_subs();
        cf.compute_declared_locals();

        let key = Symbol::intern(&key_str);
        // A method of a class declared at the unit's top level resolves the
        // unit's names as a top-level sub does: its frame hides what a
        // calling mainline block declares and its code names (a block's `my
        // class Node` read as the method's bare `Node`, #22680).
        if cf.code.outer_is_unit
            && !self.in_lexical_scope
            && !self.lexically_in_block
            && !self.unit_top_sub_keys.contains(&key)
        {
            self.unit_top_sub_keys.push(key);
        }
        self.compiled_functions.insert(key, cf);
        Some(key)
    }

    /// Make one source-facing spelling of a lexical type resolve through the
    /// captured declaration environment in its methods.
    // Cost: O(n), n = type-name length.
    pub fn seed_lexical_type_name(&mut self, name: &str) {
        self.lexical_type_shadows.insert(name.to_string());
    }

    /// Record `syms` as an extra free-variable contribution to THIS frame's
    /// capture set (`CompiledCode::nested_routine_free_reads`), for a
    /// declaration-time expression that is evaluated from raw AST rather than
    /// from any compiled body — a method parameter's default/`where`
    /// (`method go($x = $l)`) or an attribute's default (`has $.a = $l`).
    /// Both are run at method-call / object-construction time, long after the
    /// declaring block's own frame is gone, and neither contributes ops to a
    /// `CompiledCode` the enclosing free-var scan walks, so without this the
    /// name is missing from the block's closure-env snapshot exactly like a
    /// method body's own reads were (see
    /// `news/2026-08/class-method-in-block-free-var-capture.md`).
    pub fn bubble_decl_time_free_reads(&mut self, syms: Vec<Symbol>) {
        if !syms.is_empty() {
            self.code.nested_routine_free_reads.push(syms);
        }
    }

    /// Free plain-lexical names referenced by the default values and `where`
    /// constraints of `param_defs`, harvested by compiling each expression as
    /// a standalone analysis chunk (the same throwaway-compile technique
    /// [`Self::record_type_body_captures_uncompiled`] uses). Filtered to plain
    /// variables: a standalone chunk owns no locals, so EVERY name it
    /// touches looks free, and attribute/dynamic/special names resolve through
    /// their own stores rather than the enclosing lexical env.
    pub fn decl_time_param_free_var_syms(
        &self,
        param_defs: &[crate::ast::ParamDef],
    ) -> Vec<Symbol> {
        let mut out: Vec<Symbol> = Vec::new();
        self.collect_decl_time_param_free_var_syms(param_defs, &mut out);
        out
    }

    /// [`Self::decl_time_param_free_var_syms`] into `out`, descending into
    /// sub-signatures (`*@ ($x where { ... })`): the binder evaluates their
    /// defaults and constraints from the AST too.
    // Cost: O(p * c), p = parameters at every depth, c = compiling one of
    // their default or constraint expressions.
    fn collect_decl_time_param_free_var_syms(
        &self,
        param_defs: &[crate::ast::ParamDef],
        out: &mut Vec<Symbol>,
    ) {
        for pd in param_defs {
            let exprs = pd.default.iter().chain(pd.where_constraint.as_deref());
            for expr in exprs {
                for sym in self.decl_time_expr_free_var_syms(expr) {
                    if !out.contains(&sym) {
                        out.push(sym);
                    }
                }
            }
            for nested in [&pd.sub_signature, &pd.outer_sub_signature]
                .into_iter()
                .flatten()
            {
                self.collect_decl_time_param_free_var_syms(nested, out);
            }
        }
    }

    /// Whether any parameter of `param_defs`, at any sub-signature depth, has a
    /// default or a `where` constraint.
    // Cost: O(p), p = parameters at every depth.
    pub fn has_decl_time_param_exprs(param_defs: &[crate::ast::ParamDef]) -> bool {
        param_defs.iter().any(|pd| {
            pd.default.is_some()
                || pd.where_constraint.is_some()
                || [&pd.sub_signature, &pd.outer_sub_signature]
                    .into_iter()
                    .flatten()
                    .any(|nested| Self::has_decl_time_param_exprs(nested))
        })
    }

    /// Fold the outer lexicals a signature's *declaration-time* expressions
    /// (parameter defaults and `where` constraints) reference into `code`'s OWN
    /// capture set.
    ///
    /// Those expressions are evaluated from the `ParamDef` AST at **call** time
    /// (`bind_function_args_values`) and never compile into `code.ops`, so
    /// [`crate::opcode::CompiledCode::compute_free_vars`] — a pure op scan —
    /// cannot see them. Without this fold the name is absent from
    /// `free_var_syms`, `capture_closure_env` drops it as a non-free plain user
    /// lexical, and the constraint/default silently resolves against whatever
    /// the **calling** frame happens to hold under that name: lexical scoping
    /// degrading into dynamic scoping (`sub outer { my $a = 2; sub inner($x
    /// where $a) {...} }` checked `$x` against the caller's `$a`).
    ///
    /// A name the routine declares itself — a parameter referenced by a later
    /// parameter's constraint (`sub f($a, $b where $a)`) — is bound into the
    /// callee env by the binder before the constraint runs, so it is excluded.
    pub fn fold_decl_time_param_captures(
        &self,
        code: &mut crate::opcode::CompiledCode,
        param_defs: &[crate::ast::ParamDef],
    ) {
        if !Self::has_decl_time_param_exprs(param_defs) {
            return;
        }
        for sym in self.decl_time_param_free_var_syms(param_defs) {
            if sym.with_str(|s| code.locals.iter().any(|l| l == s)) {
                continue;
            }
            if !code.free_var_syms.contains(&sym) {
                code.free_var_syms.push(sym);
            }
        }
        // A name a default or `where` writes (`$w = $n++`) needs the shared
        // cell a write in the body would give it.
        let mut bound: Vec<String> = Vec::new();
        Self::collect_signature_bound_names(param_defs, &mut bound);
        Self::visit_param_chunks(param_defs, &mut |chunk| {
            let fold = |from: &[Symbol], to: &mut Vec<Symbol>| {
                for sym in from {
                    let plain = sym.with_str(|name| {
                        crate::env::is_plain_user_lexical(name) && !bound.iter().any(|b| b == name)
                    });
                    if plain && !to.contains(sym) {
                        to.push(*sym);
                    }
                }
            };
            // A `my \v` or `my &v` is told from a bare word or a routine only by
            // the chunk, which was compiled in its scope. So is the variable of
            // a routine around the sub from one of the package's.
            for sym in &chunk.code.free_var_syms {
                let captured = sym.with_str(|name| {
                    (name.starts_with([crate::term_names::TERM_PREFIX, '&'])
                        || (chunk.code.routine_scoped_free.contains(sym)
                            && crate::env::is_plain_user_lexical(name)))
                        && !bound.iter().any(|b| b == name)
                        && !code.locals.iter().any(|l| l == name)
                });
                if captured && !code.free_var_syms.contains(sym) {
                    code.free_var_syms.push(*sym);
                }
            }
            fold(&chunk.code.free_var_writes, &mut code.free_var_writes);
            fold(
                &chunk.code.free_var_container_writes,
                &mut code.free_var_container_writes,
            );
        });
    }

    /// [`Self::decl_time_param_free_var_syms`] for one expression.
    pub fn decl_time_expr_free_var_syms(&self, expr: &Expr) -> Vec<Symbol> {
        let mut chunk_compiler = Compiler::new();
        chunk_compiler.set_current_package(self.runtime_current_package().to_string());
        chunk_compiler.current_distribution = self.current_distribution.clone();
        let body = [Stmt::Expr(expr.clone())];
        let (code, _fns) = chunk_compiler.compile(&body);
        code.free_var_syms
            .iter()
            .copied()
            // A type name is no variable read, so a capitalized name here is
            // a `$M` or `$EPS`.
            .filter(|sym| sym.with_str(crate::env::is_declaring_scope_lexical))
            .collect()
    }

    /// The qualified package name a class body's `RegisterClass` op will
    /// resolve at registration time (`exec_register_class_op`,
    /// `src/vm/vm_typedecl_ops.rs`), replicated at compile time for a
    /// statically-named class. `self.current_package` tracks the runtime's
    /// `current_package()` at the point the corresponding `RegisterDecl` op
    /// would execute (both are updated in lockstep by the same
    /// `PackageScope`/`SetCurrentPackage`/unit-package bracketing), so this
    /// produces the same qualified name `class_body_method_decl` sees as
    /// `cx.name` — EXCEPT inside a synthetic STATE-SCOPE pseudo-package
    /// (`current_package` containing `::&`, assigned to every closure/sub
    /// body purely for `state`-variable key uniqueness — see
    /// `compile_sub_body`/`compile_closure_body`), which does not track the
    /// runtime `current_package()` at all. There, `self.enclosing_package`
    /// (captured before the state-scope override, and propagated unchanged
    /// through arbitrarily deep closure nesting) IS the runtime package: a
    /// bare block/closure body never itself changes the interpreter's
    /// current package (only an explicit `class`/`package`/`module`/`unit`
    /// bracketing does, and that always sets `current_package` directly to
    /// the real name, bypassing the mangled form) — see
    /// `qualified_role_decl_name`'s identical rule and ADR-0019 D3-8d.
    pub(super) fn qualified_class_decl_name(
        &self,
        resolved_name: &str,
        is_lexical: bool,
        decl_id: u64,
    ) -> String {
        let base_package: &str = self.runtime_current_package();
        // ADR-0047 P1: every `my`/`our`-lexical class or grammar declaration
        // site with a nonzero `decl_id` registers under a MANGLED storage name
        // (`exec_register_class_op`, `Foo\u{0}<decl-id>`), not under its bare
        // qualified name. This function's whole purpose is to predict, at
        // compile time, the exact package name that op will use — so that
        // method bodies and class-body-level `our`/static declarations
        // precompiled HERE (under this predicted name) later resolve the SAME
        // bareword the runtime registration actually binds. Missing this step
        // left every `our $x` inside a `my class` unreachable from its own
        // methods: the declaration was baked "Klass::$x" (this function's
        // pre-ADR-0047 answer) while a method's runtime bareword-fallback
        // lookup used the REAL (mangled) `current_package()` at call time,
        // "Klass\u{0}<id>::$x" — two different strings
        // (`roast/S03-binding/attributes.t`, `roast/S12-attributes/class.t`).
        // This does not replicate the stub+full-definition continuation
        // special case (`lexical_class_pending_stub`) — a stub body has no
        // methods/our-decls of its own to qualify, so that gap is moot here.
        self.declared_class_storage_name(
            resolved_name,
            resolved_name.starts_with(&format!("{base_package}::")),
            is_lexical,
            decl_id,
        )
    }
}
