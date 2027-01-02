//! Lowering a source declaration into its typed declaration plan (ADR-0019).
//!
//! A declaration carries expressions of its own, separate from any routine body:
//! the computed name of `sub ::($name) {...}` and the argument of each custom
//! trait (`is native(LIB)`). They are compiled here, once, into child chunks the
//! VM runs through its normal re-entrant bytecode entry at registration time.
use super::*;
mod attr_ref_scan;
mod attribute_chunks;

impl Compiler {
    /// Lower a declaration-time expression to its own bytecode chunk (ADR-0019 C5).
    ///
    /// This replaces compiling the expression at every registration through
    /// `Interpreter::compile_block_value`, and it is deliberately compiled the
    /// same way that helper compiled it: a standalone unit with no local slots,
    /// so every variable it names resolves through the environment the
    /// declaration registers in. The package and distribution come from the
    /// declaration's own lexical position rather than from whatever routine
    /// frame happens to be live when registration runs.
    pub fn compile_decl_expr(&self, expr: &Expr) -> crate::opcode::CompiledDeclExpr {
        self.compile_decl_expr_inner(expr, false)
    }

    /// The shared setup [`Self::compile_decl_expr_inner`] and
    /// [`Self::compile_decl_stmts_chunk_in_package`] both need: a standalone
    /// child `Compiler` with no local slots, so every variable the chunk
    /// names resolves through the environment the declaration registers in.
    /// The package and distribution come from the declaration's own lexical
    /// position rather than from whatever routine frame happens to be live
    /// when registration runs.
    pub(super) fn new_decl_chunk_compiler(&self) -> Compiler {
        let mut chunk_compiler = Compiler::new();
        // The chunk's names for the variables around the declaration have no
        // slots, nor does it know which ones there are.
        chunk_compiler.set_detached_from_scopes();
        self.nest_static_info(&mut chunk_compiler, "");
        // A declaration chunk (a class body) belongs to this compilation
        // unit, so it shares the unit's fold state: its `use` has to disable
        // literal folding in the unit's method bodies too (#9944).
        chunk_compiler.fold_ctx = std::sync::Arc::clone(&self.fold_ctx);
        chunk_compiler.fold_root = false;
        // A constant visible at the declaration is known to its chunks, as it
        // is to a sub body (`inherit_fold_ctx`): a hoisted registration runs
        // a chunk before the mainline has stored the constant (#21992).
        chunk_compiler.outer_constant_values = self.visible_constant_values();
        chunk_compiler.type_body_constants = self.type_body_constants_of_chunk();
        self.inherit_imported_terms(&mut chunk_compiler);
        chunk_compiler.declaring_scopes = self.declaring_scopes.clone();
        chunk_compiler.type_body_subs = self.type_body_subs.clone();
        chunk_compiler
            .declaring_scopes
            .extend(self.full_scope_chain());
        self.seed_type_body_scopes(&mut chunk_compiler);
        chunk_compiler.native_attributes = std::sync::Arc::clone(&self.native_attributes);
        chunk_compiler
            .class_body_types
            .clone_from(&self.class_body_types);
        chunk_compiler.is_routine = self.is_routine;
        chunk_compiler.lexically_in_routine = self.lexically_in_routine;
        chunk_compiler.in_role_code = self.in_role_code;
        chunk_compiler.in_closure_body = self.in_closure_body;
        chunk_compiler.topic_is_outer = self.topic_is_outer;
        chunk_compiler.static_class_hidden = self.static_class_hidden;
        chunk_compiler.enclosing_package = Some(
            self.enclosing_package
                .clone()
                .unwrap_or_else(|| self.current_package.clone()),
        );
        chunk_compiler.outer_routine_names = self.routine_names_here();
        chunk_compiler.set_current_package(self.current_package.clone());
        // What the package's code names as a lexical (a `my` of a class body)
        // is no variable of the package in a chunk of it either.
        chunk_compiler
            .package_body_lexicals
            .clone_from(&self.package_body_lexicals);
        chunk_compiler
            .enclosing_package_ours
            .clone_from(&self.enclosing_package_ours);
        chunk_compiler.current_distribution = self.current_distribution.clone();
        chunk_compiler.last_source_line = self.last_source_line;
        // An attribute default or a class-body statement calls what the `use`s
        // around the declaration imported (ADR-8751).
        chunk_compiler.lexical_import_chain = self.lexical_import_chain.clone();
        chunk_compiler.package_import_mark = self.lexical_import_chain.len();
        chunk_compiler.import_region_chain = self.import_region_chain.clone();
        self.hand_down_import_hiders(&mut chunk_compiler);
        self.inherit_deferred_unit_sets(&mut chunk_compiler);
        // The `&` variables around the declaration, so a method of a type the
        // chunk declares (`class G { class A { method m { f() } } }` in
        // `sub mk(&f)`) reads `f` as that variable and its declaring frame
        // captures it, as a method of the outer type does.
        chunk_compiler.code.outer_code_var_names = self.visible_code_var_names();
        chunk_compiler.type_aliases = self
            .outer_type_aliases
            .iter()
            .chain(self.type_aliases.iter())
            .map(|(name, target)| (name.clone(), target.clone()))
            .collect();
        chunk_compiler.last_stmt_from = self.member_stmt_from.get();
        chunk_compiler
    }

    fn compile_decl_expr_inner(
        &self,
        expr: &Expr,
        mint_named_pair: bool,
    ) -> crate::opcode::CompiledDeclExpr {
        let mut chunk_compiler = self.new_decl_chunk_compiler();
        // An attribute's default calls the routines of the scopes around the
        // type through their bindings (`bind_attr_default_lexsubs` in the VM).
        chunk_compiler.enclosing_lexsubs = self.lexsubs_for_methods();
        // The terms of those scopes are variables the declaring frame captures.
        chunk_compiler.enclosing_sigilless.extend(
            self.sigilless_locals
                .iter()
                .chain(self.enclosing_sigilless.iter())
                .filter(|name| !self.type_body_declares_term(name))
                .cloned(),
        );
        chunk_compiler.enclosing_term_constants.extend(
            self.constant_vars_in_scope
                .iter()
                .chain(self.enclosing_term_constants.iter())
                .filter(|name| !self.type_body_declares_term(name))
                .cloned(),
        );
        chunk_compiler
            .class_body_types
            .clone_from(&self.class_body_types);
        chunk_compiler.lexical_rules.clone_from(&self.lexical_rules);
        // ADR-0021 I2/I3: a bareword-keyed fat-arrow (or colonpair, same AST
        // shape) written directly as a declaration-time trait/role argument
        // (`is foo(:bar(1))`, `role B does A[:a(1)]`) mints the named
        // flavour — this chunk is conceptually an argument list, even
        // though it's compiled as a standalone top-level statement.
        if mint_named_pair
            && matches!(expr, Expr::Binary { op, .. } if *op == crate::token_kind::TokenKind::FatArrow)
        {
            chunk_compiler.mint_named_pair = true;
        }
        let body = [Stmt::Expr(expr.clone())];
        self.hand_down_routine_scoped_names(&mut chunk_compiler);
        chunk_compiler.in_decl_chunk = true;
        let routine_names = chunk_compiler.routine_scoped_names.clone();
        // The package's term of the name is further out, as it is for what a
        // routine declares.
        let nearer = self.terms_of_blocks_in_package_body();
        chunk_compiler.routine_scoped_names.extend(nearer);
        let own_names = chunk_compiler.routine_scoped_names.clone();
        let mut constants = chunk_compiler.enclosing_term_constants.clone();
        constants.retain(|name| !chunk_compiler.enclosing_sigilless.contains(name));
        let (mut code, fns) = chunk_compiler.compile(&body);
        Self::note_routine_scoped_free(&mut code, &own_names);
        code.decl_chunk_terms = Some(self.terms_bound_once(&code, &routine_names, &constants));
        // The registration binds what a closure in the expression calls too.
        code.inherit_child_lexsub_refs();
        self.note_lexsub_origins(&mut code);
        code.package_homes = self.param_chunk_homes(&[]);
        crate::opcode::CompiledDeclExpr {
            code: std::sync::Arc::new(code),
            fns: std::sync::Arc::new(fns),
            reads_attributes: true,
        }
    }

    /// Compile a class-body statement (or, for `ClassBodyOp::LeavePhaser`, a
    /// phaser's own inner statement list) into its own standalone bytecode
    /// chunk (ADR-0019 D6-3b/c), qualifying bare variable/sub names against
    /// `package` instead of this (outer) compiler's own ambient
    /// `current_package` (ADR-0019 D6-3d) — the statement-shaped
    /// generalization of [`Self::compile_decl_expr`]: same standalone-unit
    /// compile, but for a `&[Stmt]` rather than one wrapped `Expr`, since
    /// `ClassBodyOp::Other`'s statement kinds (`use`/`need`, nested
    /// `class`/`role`, BEGIN/CHECK, EVAL, `my`/`our` lexicals, ...) are not
    /// expressions.
    ///
    /// A class-body statement is lexically INSIDE the class, so
    /// `qualify_variable_name`/`qualify_package_name` must resolve as if
    /// `current_package` were the class's own name — mirroring
    /// `compile_method_body`'s
    /// `method_compiler.set_current_package(package_name.to_string())` and
    /// the registration-time throwaway compile it replaces
    /// (`compile_method_def_in_place_with_dist`). Without this override, a
    /// bare `$foo = 42` in a top-level `class Foo { $foo = 42 }` would
    /// qualify against the OUTER (GLOBAL) package instead of `Foo::`,
    /// diverging from `run_block_raw`'s registration-time compile (which
    /// qualifies against the interpreter's `current_package()`, already
    /// switched to `Foo` by the time the class body walk runs).
    ///
    /// `ClassBodyOp::LeavePhaser` calls this with a `will leave { ... }`
    /// phaser's own *inner* body, NOT the wrapping `Stmt::Phaser` statement
    /// — `compiler/stmt.rs`'s `Stmt::Phaser { .. } => {}` catch-all arm
    /// compiles an un-lowered `PhaserKind::Leave` statement to a no-op
    /// (LEAVE is normally driven by the enclosing `BlockScope` registering
    /// a callback, not by direct statement compilation), which would make
    /// the chunk silently empty.
    pub(super) fn compile_decl_stmts_chunk_in_package(
        &self,
        stmts: &[Stmt],
        package: &str,
        class_body_static_code_vars: &std::collections::HashSet<String>,
        class_body_type_aliases: &std::collections::HashMap<String, String>,
        package_body_lexicals: &PackageChunkLexicals,
        static_class: Option<(&str, bool)>,
    ) -> crate::opcode::CompiledDeclExpr {
        let chunk_compiler = self.package_chunk_compiler(
            package,
            class_body_static_code_vars,
            class_body_type_aliases,
            package_body_lexicals,
            static_class,
        );
        Self::compile_decl_chunk(chunk_compiler, stmts)
    }

    /// The child compiler of a package-scoped declaration chunk.
    // Cost: O(v + a + l), v/a/l = the static code vars, type aliases and body lexicals.
    fn package_chunk_compiler(
        &self,
        package: &str,
        class_body_static_code_vars: &std::collections::HashSet<String>,
        class_body_type_aliases: &std::collections::HashMap<String, String>,
        package_body_lexicals: &PackageChunkLexicals,
        static_class: Option<(&str, bool)>,
    ) -> Compiler {
        let mut chunk_compiler = self.new_decl_chunk_compiler();
        chunk_compiler.set_current_package(package.to_string());
        // The chunk's code runs in `package`: its `$?PACKAGE`, and that of a
        // routine or `BEGIN` it declares, names `package`, not the scope the
        // declaration sits in (#20998).
        chunk_compiler.enclosing_package = Some(package.to_string());
        chunk_compiler.static_class = static_class.map(|(name, _)| name.to_string());
        chunk_compiler.static_class_hidden = static_class.is_some_and(|(_, hidden)| hidden);
        chunk_compiler.class_body_static_code_vars = class_body_static_code_vars.clone();
        chunk_compiler.class_body_our_code_vars = self.class_body_our_code_vars.clone();
        chunk_compiler.body_statement_unit = true;
        chunk_compiler.fatalize_calls = self.fatalize_active();
        self.inherit_my_over_our(&mut chunk_compiler);
        self.hand_homes_to_type_body(&mut chunk_compiler, package, package_body_lexicals);
        chunk_compiler.package_body_lexicals = package_body_lexicals.names.clone();
        chunk_compiler.enclosing_package_ours = package_body_lexicals.ours.clone();
        chunk_compiler.seed_enclosing_sigilless(&package_body_lexicals.sigilless);
        chunk_compiler
            .package_body_terms
            .clone_from(&package_body_lexicals.terms);
        chunk_compiler
            .type_aliases
            .extend(class_body_type_aliases.clone());
        if self.type_body_scope.is_some() {
            chunk_compiler.runs_in_type_body = true;
            chunk_compiler.mark_scope_no_block();
        }
        chunk_compiler
    }

    /// Compile parts of the class or role body `body` with `f`, the names the
    /// body declares known to the `EVAL` calls in them, and its types known.
    /// `class` is the name a class is registered under, where that is known.
    // Cost: O(b), b = the body's top-level statements, plus `f`.
    fn within_type_body_scope<R>(
        &mut self,
        body: &[Stmt],
        class: Option<&str>,
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        let mut frame = super::lex_scope::ScopeFrame::new();
        for name in Self::package_body_runtime_lexical_names(body)
            .iter()
            .chain(&Self::package_body_our_names(body))
        {
            frame.note_predeclared(name, false);
        }
        self.declaring_scopes.push(std::rc::Rc::new(frame));
        // Its own routines are nearer to an attribute's default than those of
        // the scopes around the type.
        let around_routines = std::mem::replace(
            &mut self.type_body_routine_names,
            Self::body_routine_names(body),
        );
        self.enter_type_body_subs(body);
        // What a type of a role is stored as depends on the type being composed:
        // it is only known to be nearer than one of the scopes around.
        let result = self.within_body_types(body, class, f);
        self.type_body_subs.pop();
        self.type_body_routine_names = around_routines;
        self.declaring_scopes.pop();
        result
    }

    /// The scope of the class body `body`: the variables it declares.
    // Cost: O(b), b = the body's top-level statements.
    fn type_body_frame(
        body: &[Stmt],
        name: Symbol,
        decl_id: u64,
    ) -> std::rc::Rc<super::lex_scope::ScopeFrame> {
        let mut frame: super::lex_scope::ScopeFrame = crate::ast::scope_members(body)
            .filter_map(|stmt| match stmt {
                // An `our &f` is the package's: no slot or cell has it.
                Stmt::VarDecl {
                    name, is_our: true, ..
                } if name.starts_with('&') => None,
                Stmt::VarDecl { name, .. } => Some((name.clone(), None)),
                _ => None,
            })
            .collect();
        for stmt in crate::ast::scope_members(body) {
            if let Stmt::VarDecl {
                name,
                type_constraint: Some(ty),
                is_our: false,
                ..
            } = stmt
            {
                frame.note_predeclared_type(name, ty);
            }
        }
        for term in Self::sigilless_predecls(body) {
            frame.note_future_sigilless(&term);
        }
        frame.type_body = Some(Self::type_body_tag(name, decl_id));
        frame.body_terms = Self::type_body_terms(body);
        std::rc::Rc::new(frame)
    }

    /// `ScopeFrame::type_body` of the class or role `name`.
    // Cost: O(l), l = the length of the name.
    pub(super) fn type_body_tag(name: Symbol, decl_id: u64) -> String {
        format!("{name}#{decl_id}")
    }

    /// Put `chunk`, the compiler of a part of the class body, in the scopes
    /// the part is written in.
    // Cost: O(s), s = scopes around the declaration.
    fn seed_type_body_scopes(&self, chunk: &mut Compiler) {
        let Some(body) = &self.type_body_scope else {
            return;
        };
        chunk.enclosing_scopes = self.full_scope_chain();
        chunk.enclosing_scopes.push(std::rc::Rc::clone(body));
        chunk.enclosing_unit_root = self.unit_root_index();
        chunk.outer_write_names = std::sync::Arc::clone(&self.outer_write_names);
    }

    /// Take over what the statements of a class body reach through `OUTER::`
    /// outside the body. Returns the lexicals around it that its closures read.
    // Cost: O(n), n = `ops`.
    fn absorb_body_plan_captures(&mut self, ops: &[crate::opcode::ClassBodyOp]) -> Vec<Symbol> {
        use crate::opcode::ClassBodyOp as Op;
        let mut closure_reads = Vec::new();
        for op in ops {
            let (chunk, hoist_chunk) = match op {
                Op::ClassSub {
                    chunk, hoist_chunk, ..
                } => (chunk, hoist_chunk.as_ref()),
                Op::CodeAlias { chunk, .. }
                | Op::ProtoMethod { chunk, .. }
                | Op::LeavePhaser { chunk, .. }
                | Op::Other { chunk, .. } => (chunk, None),
                Op::Attr { .. }
                | Op::Method
                | Op::Does { .. }
                | Op::AlsoIs { .. }
                | Op::TokenRule { .. } => continue,
            };
            for chunk in chunk.iter().chain(hoist_chunk) {
                self.absorb_outer_captures(&chunk.code);
                closure_reads.extend(self.share_reads_of_nested_closures(&chunk.code));
            }
        }
        closure_reads
    }

    /// Box the lexicals around a type body that a closure its statement `code`
    /// builds reads, as the attribute expressions' are
    /// ([`Self::bubble_attr_decl_captures`]): the closure (a `my $c = { $limit
    /// }`, the predicate of a `subset`) stays in the type and has to see the
    /// declaring scope's later writes. Returns their names. So are those that
    /// a method of a class nested in the statement writes.
    // Cost: O(c * n), c = closures of the statement, n = names each reads.
    fn share_reads_of_nested_closures(&mut self, code: &CompiledCode) -> Vec<Symbol> {
        let mut reads: Vec<Symbol> = Vec::new();
        for closure in &code.closure_compiled_codes {
            for sym in &closure.free_var_syms {
                if sym.with_str(crate::env::is_plain_user_lexical) && !reads.contains(sym) {
                    reads.push(*sym);
                }
            }
        }
        let mut cells = reads.clone();
        cells.extend(
            code.container_ref_capture_syms
                .iter()
                .chain(&code.needs_cell_named_sub_free)
                .filter(|sym| sym.with_str(crate::env::is_plain_user_lexical)),
        );
        if !cells.is_empty() {
            self.code.named_sub_captures.push((cells, Vec::new()));
        }
        reads
    }

    // Cost: O(n), n = size of `stmts`.
    fn compile_decl_chunk(
        mut chunk_compiler: Compiler,
        stmts: &[Stmt],
    ) -> crate::opcode::CompiledDeclExpr {
        let (code, fns) = chunk_compiler.compile(stmts);
        crate::opcode::CompiledDeclExpr {
            code: std::sync::Arc::new(code),
            fns: std::sync::Arc::new(fns),
            reads_attributes: true,
        }
    }

    /// Lower one custom trait's argument. A constant needs no chunk: it is
    /// already the value registration will use.
    pub(super) fn compile_decl_trait_arg(&self, expr: &Expr) -> crate::opcode::DeclTraitArg {
        match expr {
            Expr::Literal(value) => {
                crate::opcode::DeclTraitArg::Literal(crate::value::Value::from(value.clone()))
            }
            // What the parse evaluated `is default($t)` to.
            Expr::Host(_)
                if let Some(value) = expr.constant_literal()
                    && let value = crate::value::Value::from(value)
                    && matches!(value.view(), crate::value::ValueView::Package(_)) =>
            {
                crate::opcode::DeclTraitArg::Literal(value)
            }
            _ => crate::opcode::DeclTraitArg::Compiled(self.compile_decl_expr_inner(expr, true)),
        }
    }

    /// Precompile the runtime-resolved-name chunk of each top-level `method`/
    /// `submethod` declaration in a class or role body (ADR-0019 D3-1), one
    /// entry per method encountered after `SyntheticBlock` flattening —
    /// mirroring `run_class_body`/`walk_role_body`'s own flattening exactly,
    /// so registration can read a chunk by position instead of recompiling
    /// `name_expr` from raw AST on every registration. A method's fallback
    /// `name: Symbol` is not a reliable key here (unlike an attribute's
    /// unique name): an indirect declaration with a non-literal expression
    /// falls back to a shared placeholder, and ordinary multi methods
    /// legitimately share a literal name — position is the only key both
    /// sides can agree on.
    fn compile_method_name_chunks(
        &self,
        body: &[Stmt],
    ) -> Vec<Option<crate::opcode::CompiledDeclExpr>> {
        crate::ast::scope_members(body)
            .filter_map(|stmt| match stmt {
                Stmt::MethodDecl { name_expr, .. } => {
                    Some(name_expr.as_ref().map(|e| self.compile_decl_expr(e)))
                }
                _ => None,
            })
            .collect()
    }

    /// Lower a declaration's custom-trait arguments, index-aligned with its
    /// `custom_traits` list.
    fn compile_decl_trait_args(
        &self,
        custom_traits: &[(String, Option<Expr>)],
    ) -> Vec<Option<crate::opcode::DeclTraitArg>> {
        custom_traits
            .iter()
            .map(|(_, arg)| arg.as_ref().map(|e| self.compile_decl_trait_arg(e)))
            .collect()
    }

    /// Lower a `SubDecl` into the declaration-plan pool, compiling its
    /// declaration-time expressions (computed name, custom-trait arguments) into
    /// child chunks first.
    // ast-walkers: allow -- code generation: lowers a declaration and the ones nested in it
    pub fn add_sub_decl_plan(&mut self, stmt: &Stmt, mut pass: crate::ast::DeclPass) -> u32 {
        let method_form = super::method_sub_forms::unmarked_sub_form(stmt);
        if let Some((_, declarator)) = &method_form {
            pass.declarator = *declarator;
        }
        let stmt = method_form.as_ref().map_or(stmt, |(plain, _)| plain);
        let Stmt::SubDecl {
            name_expr,
            custom_traits,
            is_export,
            ..
        } = stmt
        else {
            panic!("add_sub_decl_plan expects SubDecl");
        };
        if *is_export {
            self.unit_exports_routine = true;
        }
        let name_chunk = name_expr.as_ref().map(|e| self.compile_decl_expr(e));
        let trait_args = self.compile_decl_trait_args(custom_traits);
        self.bubble_trait_arg_writes(trait_args.iter().flatten());
        // A trait argument runs at registration, before the mainline's own
        // declarations: a container it captures (`is probe(("x", $v))`) is the
        // one `my $v` fills at run time, so that declaration boxes it into a
        // shared cell (ADR-19885, through ADR-0032's capture edges).
        if self.is_mainline {
            for arg in trait_args.iter().flatten() {
                if let crate::opcode::DeclTraitArg::Compiled(chunk) = arg
                    && !chunk.code.container_ref_capture_syms.is_empty()
                {
                    let syms = chunk.code.container_ref_capture_syms.clone();
                    self.bubble_container_ref_capture_syms(&syms);
                }
            }
        }
        let definite = match stmt {
            Stmt::SubDecl { return_type, .. } => Self::definite_return_value(return_type.as_ref()),
            _ => Some(false),
        };
        let idx = match self.with_param_type_aliases_resolved(stmt) {
            Some(resolved) => self
                .code
                .add_sub_decl_plan(&resolved, name_chunk, trait_args, pass, definite),
            None => self
                .code
                .add_sub_decl_plan(stmt, name_chunk, trait_args, pass, definite),
        };
        // A block's own built-in operator routine or multi candidate binds in
        // the block's operator set (#17771, #18617).
        if let Stmt::SubDecl {
            name,
            name_expr: None,
            ..
        } = stmt
            && let Some(set) = self.block_operator_set_for(*name)
            && let Some(plan) = self.code.sub_decl_plans.last_mut()
        {
            plan.block_operator_set = Some(set);
        }
        // ADR-20766: a routine of a mainline block (`runtime/block_routine_shadow.rs`).
        if self.is_mainline
            && !self.in_lexical_scope
            && self.hoist_level() > self.unit_root_scope + 1
            && let Some(plan) = self.code.sub_decl_plans.last_mut()
        {
            plan.mainline_block = true;
        }
        idx
    }

    /// Box the outer lexicals a routine's custom-trait argument closures write
    /// into shared cells at their declaration, as a nested named sub's writes
    /// are: the closure (`is mm({ ++$seen })`) outlives the registration and
    /// must update the lexical itself, not a copy of it (#16326).
    // Cost: O(n), n = names the trait arguments write.
    fn bubble_trait_arg_writes<'a>(
        &mut self,
        args: impl Iterator<Item = &'a crate::opcode::DeclTraitArg>,
    ) {
        let mut writes: Vec<Symbol> = Vec::new();
        for arg in args {
            let crate::opcode::DeclTraitArg::Compiled(chunk) = arg else {
                continue;
            };
            let code = &chunk.code;
            for sym in code
                .free_var_writes
                .iter()
                .chain(code.free_var_container_writes.iter())
                .chain(code.needs_cell_named_sub_free.iter())
            {
                if sym.with_str(crate::env::is_plain_user_lexical) && !writes.contains(sym) {
                    writes.push(*sym);
                }
            }
        }
        if !writes.is_empty() {
            self.code.named_sub_captures.push((writes, Vec::new()));
        }
    }

    /// [`Self::add_sub_decl_plan`] for a class declaration.
    // ast-walkers: allow -- code generation: lowers a declaration and the ones nested in it
    pub fn add_class_decl_plan(&mut self, stmt: &Stmt, pass: crate::ast::DeclPass) -> u32 {
        let expanded = Self::with_expression_methods(stmt);
        let stmt = expanded.as_ref().unwrap_or(stmt);
        let Stmt::ClassDecl {
            name,
            name_expr,
            custom_traits,
            body,
            parent_args,
            is_hidden,
            is_lexical,
            decl_id,
            marks,
            parents,
            does_parents,
            hidden_parents,
            ..
        } = stmt
        else {
            panic!("add_class_decl_plan expects ClassDecl");
        };
        let saved_aliases = self.enter_type_body_native_names(body);
        let saved_imports = self.enter_type_body_imported_terms(body);
        let name_chunk = name_expr.as_ref().map(|e| self.compile_decl_expr(e));
        let trait_args = self.compile_decl_trait_args(custom_traits);
        // The body's own `use fatal` covers all of it.
        let saved_fatalize_calls = self.fatalize_calls;
        self.fatalize_calls |= Self::own_fatal_pragma(body) == Some(true);
        let routines_around = self.enter_type_body_routines(body);
        let saved_constants = self.enter_type_body_constants(
            body,
            name_expr
                .is_none()
                .then(|| self.declared_type_name(name.as_str(), self.decl_name_is_prequalified()))
                .as_deref(),
        );
        let body_frame = Self::type_body_frame(body, *name, *decl_id);
        if !body_frame.body_terms.is_empty() {
            self.declared_body_terms.insert(
                Self::type_body_tag(*name, *decl_id),
                body_frame.body_terms.clone(),
            );
        }
        let saved_body_scope = self.type_body_scope.replace(body_frame);
        let stored_as = (name_expr.is_none() && !self.in_role_body).then(|| {
            self.declared_class_storage_name(
                name.as_str(),
                self.decl_name_is_prequalified(),
                *is_lexical,
                *decl_id,
            )
        });
        let body_types = super::class_body_types::types_of_body(body, stored_as.as_deref());
        if !body_types.is_empty() {
            self.declared_body_types
                .insert(Self::type_body_tag(*name, *decl_id), body_types);
        }
        let attr_decls = self.within_type_body_scope(body, stored_as.as_deref(), |compiler| {
            compiler.compile_attributes_in(body, &[], stored_as.as_deref(), |c| {
                c.compile_class_attr_decls(body)
            })
        });
        self.bubble_attr_decl_captures(&attr_decls);
        let method_name_chunks = self.compile_method_name_chunks(body);
        let parent_arg_chunks = self.compile_parent_arg_chunks(parent_args);
        // ADR-0019 D3-8a: only a statically-named class (`name_expr` absent —
        // a `class ::($n) {...}` has no compile-time-known package to key
        // method bodies under) gets its methods' bodies compiled here; the
        // computed-name case leaves every entry `None` and keeps using the
        // registration-time throwaway compile. A hoisted forward-reference
        // shell (`hoist_type_decl_shells`) carries a full copy of every method
        // body too, but only the SOURCE-ORDER declaration's plan is ever the
        // one D3-8b/c would install from (the shell's own `RegisterDecl` is
        // superseded at runtime by the real one) — mirrors the sub side,
        // where only the source-order site compiles the body. Skip the
        // (otherwise-redundant) compile there. `exec_register_class_op`
        // skips the shell's registration-time compile to match: with no
        // keys to install from, that pass used to compile every body from
        // scratch and then have the whole `MethodDef` set thrown away
        // unread by the real declaration's registration.
        let is_hoisted_shell = pass.hoisted;
        // ADR-0019 D3-8d: a class declared inside a sub/method/closure body
        // (e.g. `subtest "..." => { my class C { ... } }`) compiles under a
        // synthetic STATE-SCOPE pseudo-package (`current_package` containing
        // `::&`, pure compile-time bookkeeping for `state`-variable key
        // uniqueness — see `qualify_variable_name`/`qualify_package_name`),
        // which does NOT track the runtime's `current_package()`. This used
        // to bail out entirely here; `qualified_class_decl_name` now resolves
        // the correct runtime package in that case too (via
        // `enclosing_package`, propagated unchanged through arbitrarily deep
        // closure nesting — see its doc comment), so no special-casing is
        // needed at this call site.
        let package_name = if name_expr.is_none() && !is_hoisted_shell {
            Some(self.declared_class_storage_name(
                name.as_str(),
                self.decl_name_is_prequalified(),
                *is_lexical,
                *decl_id,
            ))
        } else {
            None
        };
        let lexical_type_name = (*is_lexical).then(|| name.resolve());
        let lexical_type_short_name = lexical_type_name.as_deref().and_then(|name| {
            (self.in_unit_package
                && !name.starts_with("GLOBAL::")
                && marks.source_compound_name.is_none())
            .then(|| name.rsplit("::").next().unwrap_or(name).to_string())
        });
        let method_outer_lexical_slots = self.local_slots_by_name();
        let saved_method_writes = self.type_body_method_writes.replace(Default::default());
        // `is_hidden` gates the implicit `*%_` as `class_body_method_decl` does.
        let method_compiled_keys =
            self.within_class_body_names(body, package_name.as_deref(), |c| {
                c.compile_method_body_keys(
                    body,
                    package_name.as_deref(),
                    lexical_type_name.as_deref(),
                    lexical_type_short_name.as_deref(),
                    *is_hidden,
                    is_hoisted_shell,
                )
            });
        let method_writes =
            std::mem::replace(&mut self.type_body_method_writes, saved_method_writes)
                .unwrap_or_default();
        // A body `our &t` is assignable from the body's own later statements
        // (`&t = sub { ... }`), each compiled as a chunk of its own (#19152).
        let saved_our_code_vars = self.class_body_our_code_vars.clone();
        self.class_body_our_code_vars
            .extend(Self::body_our_code_var_names(body));
        let mut body_plan = self.within_class_body_names(body, package_name.as_deref(), |c| {
            c.enter_type_body_subs(body);
            let plan = c.compile_class_body_plan(
                body,
                package_name.as_deref(),
                *is_hidden,
                &method_writes,
            );
            c.type_body_subs.pop();
            plan
        });
        self.type_body_scope = saved_body_scope;
        let closure_reads = self.absorb_body_plan_captures(&body_plan);
        super::class_body_order::run_statements_after_attributes(&mut body_plan, body, *name);
        self.class_body_our_code_vars = saved_our_code_vars;
        self.fatalize_calls = saved_fatalize_calls;
        self.type_body_import_hiders.truncate(routines_around);
        self.type_body_constants = saved_constants;
        let attr_reads = self.attr_decl_free_var_syms(&attr_decls);
        let outer_types = self.outer_types_named(
            name.as_str(),
            parents
                .iter()
                .chain(does_parents)
                .chain(hidden_parents)
                .map(String::as_str),
            body,
        );
        let plan_idx = self.code.add_class_decl_plan(
            stmt,
            name_expr.is_none() && self.decl_name_is_prequalified(),
            name_chunk,
            trait_args,
            attr_decls,
            method_name_chunks,
            parent_arg_chunks,
            method_compiled_keys,
            method_outer_lexical_slots,
            body_plan,
            pass,
        );
        let plans = &mut self.code.class_decl_plans;
        let mut decls = plans
            .last_mut()
            .map(|plan| std::mem::take(&mut plan.method_decls))
            .unwrap_or_default();
        self.pin_own_native_named_params(decls.iter_mut().flat_map(|decl| &mut decl.param_defs));
        if let Some(plan) = self.code.class_decl_plans.last_mut() {
            plan.method_decls = decls;
            plan.in_nested_scope = self.decl_scope_depth > 0;
            plan.outer_types = outer_types;
            plan.box_outer_slots(&attr_reads);
            plan.box_outer_slots(&closure_reads);
        }
        if let Some(saved) = saved_imports {
            self.imported_terms = saved;
        }
        if let Some(saved) = saved_aliases {
            self.type_aliases = saved;
        }
        plan_idx
    }

    /// Lower a class body into its ordered, typed op mirror (ADR-0019
    /// D6-3a), then compile every remaining raw-statement arm's own
    /// standalone chunk (ADR-0019 D6-3b/c) —
    /// `crate::opcode::class_body_plan` classifies statements purely from
    /// the AST; only this compiler-side pass can turn a raw statement into
    /// a `CompiledDeclExpr`, since that needs a child `Compiler`
    /// (package/distribution context), not just pattern matching.
    /// `ClassSub` shares `Other`'s chunk mechanism (a top-level `SubDecl`
    /// runs through the same `class_body_other_stmt` path at registration,
    /// `ClassSub` only adds the `class_subs` tail-probe fact on top).
    /// `CodeAlias`/`ProtoMethod` (D6-3c) compile the same way — each still
    /// executes its raw statement wholesale at registration
    /// (`class_body_code_alias`'s trailing `run_block_raw`,
    /// `class_body_proto_method_decl`'s `FunctionDef.body` clone), so a
    /// single-statement chunk mirrors each exactly. `LeavePhaser` compiles
    /// its *inner* `body` instead of the wrapping `Stmt::Phaser` — see
    /// [`Self::compile_decl_stmts_chunk_in_package`]'s doc comment for why
    /// the wrapper itself would compile to a no-op — mirroring
    /// `run_class_body_leave_phasers`'s per-phaser `run_block_raw(body)`
    /// exactly. `token`/`rule` statements never reach this per-statement
    /// chunk match at all — `crate::opcode::class_body_plan` classifies
    /// them straight into `ClassBodyOp::TokenRule` (ADR-0019 F7 slice 2),
    /// which carries its own typed plan and needs no `CompiledDeclExpr`
    /// chunk (the regex body stays interpreter-executed per ADR-0009).
    /// After this, `body_plan` is a
    /// complete, compiled mirror of `legacy_body` with zero consumers.
    ///
    /// `package_name` is `None` exactly when [`Self::compile_method_body_keys`]
    /// also gets `None` (a computed class name / hoisted shell — no
    /// compile-time-known package to qualify bare variable/sub names
    /// against, see [`Self::compile_decl_stmts_chunk_in_package`]): every op
    /// keeps `chunk: None` in that case too, falling back to the
    /// registration-time `run_block_raw` path exactly like the method-body
    /// precedent falls back to `compile_method_def_in_place_with_dist`.
    fn compile_class_body_plan(
        &self,
        body: &[Stmt],
        package_name: Option<&str>,
        is_hidden: bool,
        method_writes: &(Vec<Symbol>, Vec<Symbol>),
    ) -> Vec<crate::opcode::ClassBodyOp> {
        let mut ops = crate::opcode::class_body_plan(body);
        // A method that adopts an object a slang's action minted at parse time
        // (ADR-19903) holds that live object: no cache can stand in for it.
        if body.iter().any(|stmt| {
            matches!(stmt, Stmt::MethodDecl { custom_traits: traits, .. }
                | Stmt::ProtoDecl { trait_args: traits, .. }
                if traits.iter().any(|(name, _)| name == crate::rakuast::model_hooks::MINTED_ROUTINE_TRAIT))
        }) {
            super::compile_inputs::mark_uncacheable("a method adopting a parse-time meta-object");
        }
        let Some(package_name) = package_name else {
            return ops;
        };
        let class_body_static_code_vars = body
            .iter()
            .filter_map(|stmt| match stmt {
                Stmt::VarDecl {
                    name,
                    is_our: false,
                    is_dynamic: false,
                    ..
                } if name.starts_with('&') => Some(name.clone()),
                _ => None,
            })
            .collect();
        let body_lexicals = self.package_chunk_lexicals(body);
        let hidden_routines = self.hidden_routines_of(body);
        let callable_writes = super::late_writes::unit_writes(body).captured;
        let class_body_type_aliases = body
            .iter()
            .filter_map(|stmt| match stmt {
                Stmt::VarDecl {
                    name,
                    expr: Expr::BareWord(target),
                    custom_traits,
                    constant,
                    ..
                } if constant.is_some() && !name.starts_with(['$', '@', '%', '&']) => {
                    Some((name.clone(), target.clone()))
                }
                _ => None,
            })
            .collect::<std::collections::HashMap<_, _>>();
        let does_args: Vec<Option<&Vec<Expr>>> = crate::ast::scope_members(body)
            .filter_map(|stmt| match stmt {
                Stmt::DoesDecl { args, .. } => Some(args.as_ref()),
                _ => None,
            })
            .collect();
        let mut does_idx = 0;
        // Each statement is a chunk of its own, but the body is one scope: its
        // second `my role R[...]` is a candidate beside the first (#25974).
        let mut roles_so_far = std::collections::HashSet::new();
        for op in &mut ops {
            if let crate::opcode::ClassBodyOp::Does { args, .. } = op {
                *args = does_args.get(does_idx).copied().flatten().map(|exprs| {
                    exprs
                        .iter()
                        .map(|expr| self.compile_decl_trait_arg(expr))
                        .collect()
                });
                does_idx += 1;
                continue;
            }
            if let crate::opcode::ClassBodyOp::TokenRule { plan } = op {
                plan.qq_thunk_chunks =
                    self.token_decl_qq_thunk_chunks(&plan.params, &plan.raw_body);
                continue;
            }
            if let crate::opcode::ClassBodyOp::LeavePhaser { chunk, raw } = op {
                let Stmt::Phaser {
                    body: phaser_body, ..
                } = raw
                else {
                    unreachable!("LeavePhaser op's raw statement must be Stmt::Phaser");
                };
                *chunk = Some(self.compile_decl_stmts_chunk_in_package(
                    phaser_body,
                    package_name,
                    &class_body_static_code_vars,
                    &class_body_type_aliases,
                    &body_lexicals,
                    Some((package_name, is_hidden)),
                ));
                continue;
            }
            if let crate::opcode::ClassBodyOp::ClassSub {
                chunk,
                hoist_chunk,
                raw,
                ..
            } = op
            {
                let mut sub_compiler = self.package_chunk_compiler(
                    package_name,
                    &class_body_static_code_vars,
                    &class_body_type_aliases,
                    &body_lexicals,
                    Some((package_name, is_hidden)),
                );
                sub_compiler.unit_subs_prehoisted = true;
                sub_compiler.next_sub_decl_pass.entered = true;
                *chunk = Some(Self::compile_decl_chunk(
                    sub_compiler,
                    std::slice::from_ref(raw),
                ));
                let hoisted_raw = Self::hoisted_class_sub_decl(raw);
                let mut hoist_compiler = self.package_chunk_compiler(
                    package_name,
                    &class_body_static_code_vars,
                    &class_body_type_aliases,
                    &body_lexicals,
                    Some((package_name, is_hidden)),
                );
                hoist_compiler.unit_subs_prehoisted = true;
                hoist_compiler.next_sub_decl_pass = crate::ast::DeclPass {
                    hoisted: true,
                    ..Default::default()
                };
                *hoist_chunk = Some(Self::compile_decl_chunk(
                    hoist_compiler,
                    std::slice::from_ref(&hoisted_raw),
                ));
                continue;
            }
            let (chunk, raw) = match op {
                crate::opcode::ClassBodyOp::Other { chunk, raw, .. }
                | crate::opcode::ClassBodyOp::CodeAlias { chunk, raw }
                | crate::opcode::ClassBodyOp::ProtoMethod { chunk, raw } => (chunk, raw),
                _ => continue,
            };
            let mut chunk_compiler = self.package_chunk_compiler(
                package_name,
                &class_body_static_code_vars,
                &class_body_type_aliases,
                &body_lexicals,
                Some((package_name, is_hidden)),
            );
            chunk_compiler.body_statement_is_block = matches!(raw, Stmt::Block(_));
            chunk_compiler.seed_enclosing_lexsubs(hidden_routines.iter().copied());
            chunk_compiler
                .lexical_roles_current_scope
                .clone_from(&roles_so_far);
            roles_so_far.extend(
                crate::ast::scope_members(std::slice::from_ref(raw)).filter_map(
                    |stmt| match stmt {
                        Stmt::RoleDecl {
                            name,
                            is_lexical: true,
                            ..
                        } => Some((*name, false)),
                        _ => None,
                    },
                ),
            );
            // The topic of the next statement is the one around the class, not
            // the value of this one.
            chunk_compiler.unit_tail_discards = true;
            // A body `my` a method writes or rebinds is declared in a shared
            // cell, as a named sub's outer write is: a method called while the
            // body still runs then writes the body's variable through it, not
            // a copy in its own frame. So is a scalar that a closure or a sub
            // of another statement writes: this chunk does not contain it.
            let (writes, rebinds) = method_writes;
            let declared: Vec<Symbol> = crate::ast::scope_members(std::slice::from_ref(raw))
                .filter_map(|stmt| match stmt {
                    Stmt::VarDecl { name, is_our, .. } => Some((name, *is_our)),
                    _ => None,
                })
                .filter_map(|(name, is_our)| {
                    let sym = Symbol::intern(name);
                    let shared = writes.contains(&sym)
                        || rebinds.contains(&sym)
                        || !is_our
                            && !name.starts_with(['@', '%', '&'])
                            && callable_writes.contains(name);
                    shared.then_some(sym)
                })
                .collect();
            for sym in declared.iter().filter(|sym| rebinds.contains(sym)) {
                chunk_compiler.code.note_rebound_name(&sym.resolve());
            }
            if !declared.is_empty() {
                chunk_compiler
                    .code
                    .named_sub_captures
                    .push((declared, Vec::new()));
            }
            *chunk = Some(Self::compile_decl_chunk(
                chunk_compiler,
                std::slice::from_ref(raw),
            ));
        }
        ops
    }

    /// Clone a class-body `Stmt::SubDecl` (to be registered in the hoist pass)
    /// with user-defined custom traits stripped, mirroring the per-statement hoist
    /// copy `Compiler::hoist_sub_decls` builds at the compilation-unit level
    /// (`lexical_hoist: false` — a class body is a package scope, not a
    /// nested lexical one, so lexical-hoist's local-slot writeback does
    /// not apply here). A custom trait like `is native(LIB)` may depend on a
    /// `use` that has not run yet this early; the in-sequence registration
    /// (the unmarked `chunk`, still compiled from `raw` unchanged) validates
    /// traits for real once every preceding class-body statement has run.
    fn hoisted_class_sub_decl(raw: &Stmt) -> Stmt {
        let mut hoisted = raw.clone();
        if let Stmt::SubDecl { custom_traits, .. } = &mut hoisted {
            custom_traits.retain(|(t, _)| crate::ast::routine_trait::is_kept_ahead(t));
        }
        hoisted
    }

    /// Compile each top-level `method`/`submethod` declaration's body to
    /// main-pass bytecode (ADR-0019 D3-8a), in the same `SyntheticBlock`-
    /// flattened order [`Self::compile_method_name_chunks`] and
    /// `compile_method_decls` (`opcode.rs`) already walk, so the returned
    /// vec shares their position cursor. `package_name` is `None` when the
    /// declaring class/role's own name is computed — no static package to
    /// key bodies under, so every entry stays `None`. A method whose OWN
    /// name is computed (`method ::($n) {...}`) also stays `None` regardless
    /// of the package, mirroring D3-1's `method_name_chunks` fallback for
    /// the same case.
    ///
    /// This pass is also where a class/role body's outer-lexical captures are
    /// harvested: [`Self::compile_method_body`] records them as a byproduct of
    /// the one compile it already does, and the methods it skips fall back to
    /// [`Self::record_type_body_captures_uncompiled`]. `is_hoisted_shell`
    /// suppresses even that fallback — the shell is superseded by the real,
    /// source-position declaration, whose own pass records the identical set.
    #[allow(clippy::too_many_arguments)]
    fn compile_method_body_keys(
        &mut self,
        body: &[Stmt],
        package_name: Option<&str>,
        lexical_type_name: Option<&str>,
        lexical_type_short_name: Option<&str>,
        is_hidden: bool,
        is_hoisted_shell: bool,
    ) -> Vec<Option<Symbol>> {
        let flattened = crate::ast::scope_members(body);
        let package_name = package_name.map(str::to_string);
        let mut keys = Vec::new();
        // A `my &k` declared in the type body is an assignable Callable
        // container for every method body (`&k = ...` is not a routine-name
        // assignment); the scope-blind method compilers learn it from here.
        let saved_static_code_vars = self.class_body_static_code_vars.clone();
        // A body `our &t` is assignable from a method body too (`&t = ...`
        // writes the package cell the body declaration shares, #19159).
        let saved_native_attributes = std::mem::replace(
            &mut self.native_attributes,
            std::sync::Arc::new(Self::native_attributes_of(body)),
        );
        let saved_method_our_code_vars = self.class_body_our_code_vars.clone();
        self.class_body_our_code_vars
            .extend(Self::body_our_code_var_names(body));
        self.class_body_static_code_vars
            .extend(crate::ast::scope_members(body).filter_map(|s| match s {
                Stmt::VarDecl {
                    name,
                    is_our: false,
                    is_dynamic: false,
                    ..
                } if name.starts_with('&') => Some(name.clone()),
                _ => None,
            }));
        let saved_routine_names = std::mem::replace(
            &mut self.type_body_routine_names,
            Self::body_routine_names(body),
        );
        self.enter_type_body_subs(body);
        // The type body's own `Stmt::SetLine` markers are what tell each method
        // which line its `method` keyword sits on. The nested `method_compiler`
        // `compile_method_body` spins up is a bare `Compiler::new()` with no
        // line history of its own, and the method BODY's first `SetLine` is the
        // first statement's line (not the declaration's), so the declaration
        // line has to be tracked here, walking the body in source order.
        let mut decl_line = self.last_source_line;
        let member_around = self.member_stmt_from.take();
        for stmt in flattened {
            if let Stmt::SetLine(line, span) = stmt {
                decl_line = Some(*line);
                self.note_member_statement(*span);
                continue;
            }
            // The walk is in source order, so a `use fatal` in a role body
            // covers the methods declared after it (#11452).
            if self.in_role_body
                && let Stmt::Use { module, .. } = stmt
                && module == "fatal"
            {
                self.fatal_pragma_active = true;
                continue;
            }
            // A non-trivial `proto method` body is compiled here too, so it
            // sees the routines the `use`s around the class bound
            // (`lexical_import_chain`); registration finds it by its
            // deterministic key (`proto_method_body_key`) and not by position.
            if let Stmt::ProtoDecl {
                name,
                param_defs,
                body,
                return_type,
                is_method: true,
                ..
            } = stmt
                && let Some(package_name) = &package_name
                && !body
                    .iter()
                    .filter(|s| !s.is_marker())
                    .all(|s| matches!(s, Stmt::Expr(Expr::Whatever)))
            {
                self.compile_method_body(
                    package_name,
                    lexical_type_name,
                    lexical_type_short_name,
                    name.as_str(),
                    param_defs,
                    body,
                    false,
                    false,
                    return_type.as_ref(),
                    decl_line,
                );
                continue;
            }
            // A `{*}`-only `proto method` compiles no body, but a `where` in
            // its signature still runs against this scope's variables when
            // the proto binds it (#23033): record what it captures as an
            // uncompiled type-body routine does.
            if let Stmt::ProtoDecl {
                params,
                param_defs,
                body,
                is_method: true,
                ..
            } = stmt
                && !is_hoisted_shell
                && param_defs.iter().any(|pd| pd.where_constraint.is_some())
            {
                self.record_type_body_captures_uncompiled(params, param_defs, body);
            }
            // A `sub` / `my sub` of the type body is installed at run time like a
            // method, with no closure-creation op: the frame lexicals it writes
            // must be boxed at their declaration like a method's (#15782).
            if let Stmt::SubDecl {
                params,
                param_defs,
                body,
                ..
            } = stmt
            {
                if !is_hoisted_shell {
                    self.record_type_body_captures_uncompiled(params, param_defs, body);
                }
                continue;
            }
            if let Stmt::TokenDecl {
                name, params, body, ..
            }
            | Stmt::RuleDecl {
                name, params, body, ..
            } = stmt
                && !is_hoisted_shell
                && let Some(captures) =
                    Self::without_own_names(self.token_decl_regex_captures(body), *name, params)
            {
                self.note_token_reads(&captures);
            }
            let Stmt::MethodDecl {
                name,
                params,
                param_defs,
                body,
                is_rw,
                is_raw,
                return_type,
                nested_capture_names,
                nested_capture_subs,
                ..
            } = stmt
            else {
                continue;
            };
            // An `EVAL` in the method sees what the blocks around it declare.
            self.next_method_eval_names = nested_capture_names.as_slice().into();
            self.next_method_block_names = nested_capture_names.iter().cloned().collect();
            self.next_method_block_subs.clone_from(nested_capture_subs);
            // A dynamically named method (`method ::('x') { ... }`) is compiled
            // here too: its body must see the routines the `use`s around the
            // class bound (`lexical_import_chain`), which the registration-time
            // compile never learns. The method name only feeds the key text; the
            // registration finds the key by position.
            let key = match &package_name {
                Some(package_name) => self.compile_method_body(
                    package_name,
                    lexical_type_name,
                    lexical_type_short_name,
                    name.as_str(),
                    param_defs,
                    body,
                    is_hidden,
                    // The rw-tail compile keys off the whole rw-capability
                    // declaration, not the `is rw` trait alone — same rule the
                    // `sub` path states (`compile_sub_body`'s `is_rw || is_raw`).
                    *is_rw || *is_raw,
                    return_type.as_ref(),
                    decl_line,
                ),
                _ => None,
            };
            self.next_method_eval_names = std::rc::Rc::from([]);
            if key.is_none() && !is_hoisted_shell {
                self.record_type_body_captures_uncompiled(params, param_defs, body);
            }
            keys.push(key);
        }
        self.class_body_static_code_vars = saved_static_code_vars;
        self.class_body_our_code_vars = saved_method_our_code_vars;
        self.native_attributes = saved_native_attributes;
        self.member_stmt_from.set(member_around);
        self.type_body_routine_names = saved_routine_names;
        self.type_body_subs.pop();
        keys
    }

    /// Compile what follows, until `type_body_subs` is popped, as code of the
    /// type body `body`, whose `sub`s hide the code variables around the type.
    // Cost: O(s), s = the body's top-level statements.
    fn enter_type_body_subs(&mut self, body: &[Stmt]) {
        let subs = crate::ast::scope_members(body)
            .filter_map(|stmt| match stmt {
                Stmt::SubDecl { name, .. } => Some(*name),
                _ => None,
            })
            .collect();
        let scopes_around = self.enclosing_scopes.len() + self.local_scopes.len();
        self.type_body_subs
            .push((scopes_around, std::rc::Rc::new(subs)));
    }

    /// The names a type body binds a routine under (`sub f`, `my &f`,
    /// `my method f`), which hide a routine of the scopes around the type.
    // Cost: O(s), s = the body's top-level statements.
    fn body_routine_names(body: &[Stmt]) -> Vec<Symbol> {
        crate::ast::scope_members(body)
            .filter_map(|s| match s {
                Stmt::SubDecl { name, .. }
                | Stmt::ProtoDecl {
                    name,
                    is_method: false,
                    ..
                }
                | Stmt::MethodDecl {
                    name, is_my: true, ..
                }
                | Stmt::MethodDecl {
                    name, is_our: true, ..
                } => Some(*name),
                Stmt::VarDecl { name, .. } => name.strip_prefix('&').map(Symbol::intern),
                _ => None,
            })
            .collect()
    }

    /// The code variables a type body declares `our` (`our &t`), by their
    /// `VarDecl` name.
    // Cost: O(s), s = the body's top-level statements.
    fn body_our_code_var_names(body: &[Stmt]) -> impl Iterator<Item = String> + '_ {
        crate::ast::scope_members(body).filter_map(|s| match s {
            Stmt::VarDecl {
                name, is_our: true, ..
            } if name.starts_with('&') => Some(name.clone()),
            _ => None,
        })
    }

    /// Lower each parent/role bracket argument list to declaration-trait-arg
    /// chunks (ADR-0019 D4-2), keyed by the same concatenated parent string
    /// `parents`/`does_parents`/`hidden_parents` already use as a registry
    /// lookup key. No consumer reads this yet (D4-3).
    fn compile_parent_arg_chunks(
        &self,
        parent_args: &[(String, Vec<Expr>)],
    ) -> Vec<(String, Vec<crate::opcode::DeclTraitArg>)> {
        parent_args
            .iter()
            .map(|(key, args)| {
                (
                    key.clone(),
                    args.iter()
                        .map(|e| self.compile_decl_trait_arg(e))
                        .collect(),
                )
            })
            .collect()
    }

    /// Precompile a full `CompiledAttrDecl` for each `has` declaration a
    /// class body declares directly in its own body (ADR-0019 D2b
    /// remainder/D10), keyed by attribute name so `class_body_has_decl` can
    /// look one up without depending on its registration-time walk visiting
    /// attributes in exactly this order. Includes a class-level `our`/`my`
    /// attribute too (unlike `class_own_attribute_names`, which is
    /// per-instance-attribute-only and correctly keeps excluding them) —
    /// `class_body_has_decl` branches on `decl.is_our`/`decl.is_my` itself
    /// once it has the descriptor, so there is no reason for this table not
    /// to carry every `has` statement's descriptor. Traversal
    /// (SyntheticBlock-flattened top level, plus everything
    /// [`crate::opcode::collect_nested_has_decl_stmts`] finds nested inside a
    /// body `sub`/`method` or any control-flow block within either, #8441)
    /// is the same shape `class_own_attribute_names`/
    /// `collect_nested_has_decl_names` use, which the earlier
    /// `collect_attr_is_default_chunks` did NOT share, double-pushing a
    /// nested-sub `has ... is default` (once from the `SubDecl` arm's direct
    /// loop, once from its own recursive call re-matching the same
    /// statement). Sharing the one walker avoids that trap by construction.
    fn compile_class_attr_decls(
        &self,
        body: &[Stmt],
    ) -> Vec<(Symbol, crate::opcode::CompiledAttrDecl)> {
        let flattened = crate::ast::scope_members(body);
        // Mirrors `compile_method_body_keys`'s `decl_line` walk: the type
        // body's own `Stmt::SetLine` markers are what tell each `has` which
        // line its keyword sits on, so the line has to be tracked here,
        // walking the body in source order, rather than read off `stmt`
        // itself (`Stmt::HasDecl` carries no line of its own).
        let mut decl_line = self.last_source_line;
        let mut out: Vec<(Symbol, crate::opcode::CompiledAttrDecl)> = Vec::new();
        let around = self.member_stmt_from.take();
        for stmt in flattened {
            if let Stmt::SetLine(line, span) = stmt {
                decl_line = Some(*line);
                self.note_member_statement(*span);
                continue;
            }
            if let Stmt::HasDecl { name, .. } = stmt {
                let mut decl = self.compile_class_attr_decl(stmt);
                decl.decl_line = decl_line;
                out.push((*name, decl));
            }
        }
        self.member_stmt_from.set(around);
        let mut nested = Vec::new();
        crate::opcode::collect_nested_has_decl_stmts(body, &mut nested);
        for stmt in nested {
            if let Stmt::HasDecl { name, .. } = stmt {
                out.push((*name, self.compile_class_attr_decl(stmt)));
            }
        }
        out
    }

    /// Hand the outer lexicals the attribute DEFAULT and `where` expressions
    /// of a class/role body name to the declaring frame: their reads join its
    /// capture set ([`Self::bubble_decl_time_free_reads`]), and every one of
    /// them, read or written, is boxed into a shared cell at its declaration,
    /// as a method body's writes are (`compile_method_body`'s
    /// `named_sub_captures` push).
    ///
    /// The expressions run at construction time, long after registration and
    /// usually from another frame. Registration captures each named lexical's
    /// binding (`Interpreter::capture_attr_decl_lexicals`), and only a cell
    /// is that binding rather than a copy of its value: a write from the
    /// default (`has $.n = ++$count`) has to reach the lexical, and a read has
    /// to see the declaring scope's later writes (#13340).
    // Cost: O(n), n = names the attribute expressions read or write.
    fn bubble_attr_decl_captures(
        &mut self,
        attr_decls: &[(Symbol, crate::opcode::CompiledAttrDecl)],
    ) {
        let reads = self.attr_decl_free_var_syms(attr_decls);
        let mut writes: Vec<Symbol> = Vec::new();
        let chunks = attr_decls
            .iter()
            .flat_map(|(_, decl)| decl.declaration_args())
            .filter_map(|arg| match arg {
                crate::opcode::DeclTraitArg::Compiled(chunk) => Some(&chunk.code),
                _ => None,
            });
        for sym in chunks.flat_map(|code| &code.free_var_rebinds) {
            self.code.note_rebound_name(&sym.resolve());
        }
        for (_, decl) in attr_decls {
            for arg in decl.declaration_args() {
                let crate::opcode::DeclTraitArg::Compiled(chunk) = arg else {
                    continue;
                };
                self.absorb_outer_captures(&chunk.code);
                let code = &chunk.code;
                for sym in code
                    .free_var_writes
                    .iter()
                    .chain(code.free_var_container_writes.iter())
                    .chain(code.needs_cell_named_sub_free.iter())
                {
                    if sym.with_str(crate::env::is_plain_user_lexical) && !writes.contains(sym) {
                        writes.push(*sym);
                    }
                }
            }
        }
        let mut cells = writes.clone();
        for sym in &reads {
            if !cells.contains(sym) {
                cells.push(*sym);
            }
        }
        self.bubble_decl_time_free_reads(reads);
        if !cells.is_empty() {
            self.code.named_sub_captures.push((cells, Vec::new()));
        }
    }

    /// The declaration of a `has` in a block or routine of a class body, with
    /// its default when that one reads a variable or a routine of the scope
    /// the statement stands in; the frame then boxes the variables, as the
    /// one of a class declaration does.
    // Cost: O(n), n = size of the default.
    pub(super) fn nested_attr_decl(
        &mut self,
        stmt: &Stmt,
    ) -> (crate::opcode::CompiledAttrDecl, Vec<Symbol>) {
        let Stmt::HasDecl {
            default: Some(default),
            ..
        } = stmt
        else {
            let chunks = crate::opcode::AttrDeclChunks::default();
            let decl = crate::opcode::CompiledAttrDecl::from_stmt(stmt, chunks);
            return (decl, Vec::new());
        };
        // The chunk is compiled in the package, whose names these are not.
        let around = self.package_body_lexicals.clone();
        self.package_body_lexicals
            .extend(self.local_map.keys().cloned());
        self.package_body_lexicals
            .extend(self.body_block_names.iter().cloned());
        let decl = self.compile_class_attr_decl(stmt);
        self.package_body_lexicals = around;
        let decls = [(Symbol::intern(&decl.name), decl)];
        self.bubble_attr_decl_captures(&decls);
        let [(_, decl)] = decls;
        let mut routines = self.routine_names_here();
        if !routines.is_empty() {
            let mut names = NamesIn::default();
            crate::ast_visit::Visit::visit_expr(&mut names, default);
            routines.retain(|routine| routine.with_str(|name| names.0.contains(name)));
        }
        (decl, routines)
    }

    /// Free plain-lexical names referenced by the attribute DEFAULT and
    /// `where` expressions of a class/role body, so the declaring frame can
    /// capture them (see [`Self::bubble_decl_time_free_reads`]). These chunks
    /// run at object-construction time — long after the declaring block's own
    /// frame is gone — and are compiled as standalone units
    /// ([`Self::compile_decl_expr_inner`]) that the enclosing frame's free-var
    /// scan never walks, so `my $l = 42; my &blk = { my class C { has $.a = $l
    /// }; C.new.a }; blk()` would otherwise read `Any`.
    ///
    /// A standalone chunk owns no locals, so every name it touches looks free;
    /// the plain-user-lexical filter keeps attribute/dynamic/special names
    /// (which resolve through their own stores) out of the capture set.
    fn attr_decl_free_var_syms(
        &self,
        attr_decls: &[(Symbol, crate::opcode::CompiledAttrDecl)],
    ) -> Vec<Symbol> {
        let mut out: Vec<Symbol> = Vec::new();
        for (_, decl) in attr_decls {
            for arg in decl.declaration_args() {
                let syms: Vec<Symbol> = match arg {
                    crate::opcode::DeclTraitArg::Compiled(chunk) => chunk
                        .code
                        .free_var_syms
                        .iter()
                        .copied()
                        .chain(chunk.code.eval_reachable_syms())
                        .filter(|sym| sym.with_str(crate::env::is_declaring_scope_lexical))
                        .collect(),
                    crate::opcode::DeclTraitArg::Ast(expr) => {
                        self.decl_time_expr_free_var_syms(expr)
                    }
                    crate::opcode::DeclTraitArg::Literal(_) => Vec::new(),
                };
                for sym in syms {
                    if !out.contains(&sym) {
                        out.push(sym);
                    }
                }
            }
        }
        out
    }

    /// Build one attribute's typed descriptor, precompiling its `is
    /// default(...)`, defaults, constraints and custom trait arguments
    /// (ADR-0019 D2c-1/D2c-4) inline instead of leaving them as raw `Expr`s
    /// for a registration-time `eval_block_value`/`.as_expr()` call.
    fn compile_class_attr_decl(&self, stmt: &Stmt) -> crate::opcode::CompiledAttrDecl {
        crate::opcode::CompiledAttrDecl::from_stmt(stmt, self.compile_attr_decl_chunks(stmt))
    }

    /// [`Self::add_sub_decl_plan`] for a role declaration. A role's name is
    /// always compile-time known, so only its trait arguments are lowered.
    // ast-walkers: allow -- code generation: lowers a declaration and the ones nested in it
    pub fn add_role_decl_plan(&mut self, stmt: &Stmt, pass: crate::ast::DeclPass) -> u32 {
        let expanded = Self::with_expression_methods(stmt);
        let stmt = expanded.as_ref().unwrap_or(stmt);
        let marked = super::role_value_params::with_readonly_marks(stmt);
        let stmt = marked.as_ref().unwrap_or(stmt);
        let Stmt::RoleDecl {
            name,
            custom_traits,
            is_lexical,
            decl_id,
            body,
            type_param_defs,
            marks,
            ..
        } = stmt
        else {
            panic!("add_role_decl_plan expects RoleDecl");
        };
        let saved_aliases = self.enter_type_body_native_names(body);
        let saved_imports = self.enter_type_body_imported_terms(body);
        let trait_args = self.compile_decl_trait_args(custom_traits);
        let routines_around = self.enter_type_body_routines(body);
        let saved_constants = self.enter_type_body_constants(body, None);
        let saved_body_scope = {
            // The role's parameters are variables of its body.
            let mut frame = (*Self::type_body_frame(body, *name, *decl_id)).clone();
            for param in type_param_defs {
                frame.entry(param.name.clone()).or_insert(None);
            }
            self.type_body_scope.replace(std::rc::Rc::new(frame))
        };
        let role = self.declared_class_storage_name(
            name.as_str(),
            self.decl_name_is_prequalified(),
            *is_lexical,
            *decl_id,
        );
        let attr_decls = self.within_type_body_scope(body, None, |compiler| {
            compiler.compile_attributes_in(body, type_param_defs, Some(&role), |c| {
                c.compile_role_attr_decls(body)
            })
        });
        self.type_body_constants = saved_constants;
        self.bubble_attr_decl_captures(&attr_decls);
        let method_name_chunks = self.compile_method_name_chunks(body);
        let parent_ops = self.compile_role_parent_ops(body);
        // ADR-0019 D3-8a: `role_body_method_decl` always passes `is_hidden:
        // false` and never auto-detects a bare `@_` read (unlike the class
        // walker) — see its doc comment — so mirror both here exactly. Skip
        // the (otherwise fully redundant — the role hoist shell keeps the
        // whole original body, unlike the class shell) compile for a
        // hoisted forward-reference shell, mirroring `add_class_decl_plan`.
        let is_hoisted_shell = pass.hoisted;
        // ADR-0019 D3-8d: see `add_class_decl_plan`'s identical comment — a
        // role declared inside a sub/closure body (e.g. `subtest "..." => {
        // my role R { ... } }`) compiles under a synthetic STATE-SCOPE
        // pseudo-package, but `qualified_role_decl_name` now resolves the
        // correct runtime package in that case via `enclosing_package`, so no
        // special-casing is needed at this call site either.
        let package_name = if is_hoisted_shell {
            None
        } else {
            Some(self.declared_type_name(name.as_str(), self.decl_name_is_prequalified()))
        };
        let lexical_type_name = is_lexical.then(|| name.resolve());
        let lexical_type_short_name = lexical_type_name.as_deref().and_then(|name| {
            (self.in_unit_package
                && !name.starts_with("GLOBAL::")
                && marks.source_compound_name.is_none())
            .then(|| name.rsplit("::").next().unwrap_or(name).to_string())
        });
        let role_param_scope: crate::compiler::lex_scope::ScopeFrame = type_param_defs
            .iter()
            .filter(|p| p.name.starts_with('&'))
            .map(|p| (p.name.clone(), None))
            .collect();
        let saved_role_param_scope = std::mem::replace(
            &mut self.role_param_scope,
            (!role_param_scope.is_empty()).then_some(role_param_scope),
        );
        let saved_in_role_body = std::mem::replace(&mut self.in_role_body, true);
        let saved_in_role_code = std::mem::replace(&mut self.in_role_code, true);
        // An enclosing `use fatal` does not reach a role body (rakudo; #11452):
        // only a `use fatal` written inside the body does, from where it stands.
        let saved_fatal_pragma_active = std::mem::replace(&mut self.fatal_pragma_active, false);
        let saved_fatalize_calls = std::mem::replace(&mut self.fatalize_calls, false);
        let saved_role_type_params = std::mem::replace(
            &mut self.role_type_param_names,
            type_param_defs
                .iter()
                .map(|p| p.name.clone())
                // `R[::T]`: the word `T`, not a `$T`.
                .chain(type_param_defs.iter().filter_map(|p| {
                    let capture = p.type_capture.as_deref()?;
                    Some(crate::term_names::term_key(capture))
                }))
                .collect(),
        );
        // A type of a parametric role's body may differ by composition.
        let storage_name = type_param_defs.is_empty().then(|| {
            self.declared_class_storage_name(
                name.as_str(),
                self.decl_name_is_prequalified(),
                *is_lexical,
                *decl_id,
            )
        });
        let method_compiled_keys = self.within_body_types(body, storage_name.as_deref(), |c| {
            c.compile_method_body_keys(
                body,
                package_name.as_deref(),
                lexical_type_name.as_deref(),
                lexical_type_short_name.as_deref(),
                false,
                is_hoisted_shell,
            )
        });
        self.in_role_body = saved_in_role_body;
        self.in_role_code = saved_in_role_code;
        self.role_param_scope = saved_role_param_scope;
        self.role_type_param_names = saved_role_type_params;
        // ADR-0019 D8-2: unlike `method_compiled_keys` above (whose
        // `package_name`-gated skip is harmless — the shell registration
        // installs uncompiled `MethodDef`s that the real declaration
        // replaces, and the two on-demand compile nets
        // `populate_uncompiled_method` / `run_resolved_method_celled` cover
        // the narrow window in between), `deferred_body_ops` is
        // the ONLY source `run_role_body_for_composition`/
        // `run_composed_role_deferred_body` read since D8-2's consumer
        // cutover. A role's hoisted shell is not a throwaway stub the
        // way a class's is — it "keeps the whole original body" (D3-8a's
        // comment above) and is the SAME plan the real, source-position
        // declaration re-registers from (confirmed via `rust-gdb`:
        // `exec_register_role_op` reads the identical `idx` both times for
        // a top-level role). Gating this on `is_hoisted_shell` therefore
        // left it permanently empty for any top-level role with a deferred
        // body statement, silently skipping composition side effects
        // (`t/indirect-declarator-names.t`'s `role RIndirect { my constant
        // rname = 'rsecond'; ... method ::(rname) {...} ... }` caught this:
        // the indirect method name never resolved because the constant
        // that names it never ran). Always compute it.
        let package_name = package_name.unwrap_or_else(|| {
            self.declared_type_name(name.as_str(), self.decl_name_is_prequalified())
        });
        let type_params: Vec<_> = type_param_defs.iter().map(|p| p.name.clone()).collect();
        let deferred_body_ops = self.within_body_types(body, storage_name.as_deref(), |c| {
            c.enter_type_body_subs(body);
            let ops = c.compile_role_deferred_body(body, &package_name, &role, &type_params);
            c.type_body_subs.pop();
            ops
        });
        self.type_body_scope = saved_body_scope;
        for op in &deferred_body_ops {
            if let Some(chunk) = &op.chunk {
                self.absorb_outer_captures(&chunk.code);
                self.share_reads_of_nested_closures(&chunk.code);
            } else if let Stmt::SubsetDecl {
                predicate: Some(predicate),
                ..
            } = &op.raw
            {
                // Compiled for each composition.
                let reads = self.decl_time_expr_free_var_syms(predicate);
                self.code.named_sub_captures.push((reads, Vec::new()));
            }
        }
        self.type_body_import_hiders.truncate(routines_around);
        self.fatal_pragma_active = saved_fatal_pragma_active;
        self.fatalize_calls = saved_fatalize_calls;
        let method_outer_lexical_slots = self.local_slots_by_name();
        let outer_types = self.outer_types_named(name.as_str(), std::iter::empty(), body);
        let nested = self.is_routine
            || self.in_lexical_scope
            || self.hoist_level() > self.unit_root_scope + 1;
        // The body of a loop does not give its types back yet, so a role that
        // hid the outer one would still do so above its declaration on the next
        // iteration. One with parameters stays a candidate beside the outer
        // role there, which answers for the arguments it does not take.
        let hides_outer = *is_lexical
            && nested
            && !(self.in_real_loop_body && !type_param_defs.is_empty())
            && self
                .lexical_roles_current_scope
                .insert((*name, pass.hoisted));
        let plan_idx = self.code.add_role_decl_plan(
            stmt,
            self.decl_name_is_prequalified(),
            trait_args,
            attr_decls,
            method_name_chunks,
            parent_ops,
            method_compiled_keys,
            method_outer_lexical_slots,
            deferred_body_ops,
            pass,
        );
        let plans = &mut self.code.role_decl_plans;
        let mut decls = plans
            .last_mut()
            .map(|plan| std::mem::take(&mut plan.method_decls))
            .unwrap_or_default();
        self.pin_own_native_named_params(decls.iter_mut().flat_map(|decl| &mut decl.param_defs));
        if let Some(plan) = self.code.role_decl_plans.last_mut() {
            plan.method_decls = decls;
            plan.outer_types = outer_types;
            plan.hides_outer = hides_outer;
        }
        if let Some(saved) = saved_imports {
            self.imported_terms = saved;
        }
        if let Some(saved) = saved_aliases {
            self.type_aliases = saved;
        }
        plan_idx
    }

    /// The names a statement chunk of the package body `body` resolves as
    /// lexicals rather than as package variables: the body's own `my`s and
    /// the declaring scopes' lexicals, less what the body declares `our`.
    // Cost: O(b + l), b = body statements, l = lexicals of the declaring scopes.
    fn package_chunk_lexicals(&self, body: &[Stmt]) -> PackageChunkLexicals {
        // The declaring scope's lexicals are in scope for the body too, and a
        // lexical always wins over a same-named package variable: a body
        // statement `$z = 4` writes the outer `my $z`, not `$C::z`. Compiling
        // it package-qualified made the write land on a stray `C::z` that the
        // registration then copied over the outer binding by value, cutting a
        // method capture off the outer variable's shared cell (#11086). A
        // name the body itself declares `our` is a package variable there.
        let mut body_lexicals = Self::package_body_lexical_names(body);
        let own = body_lexicals.clone();
        let body_our_names = Self::package_body_our_names(body);
        // A package declared in a package body: the outer body's chunk names
        // these as lexicals, and so does the inner one's (#21002).
        body_lexicals.extend(
            self.package_body_lexicals
                .iter()
                .filter(|name| !body_our_names.contains(name.as_str()))
                .cloned(),
        );
        // So are the `our` names of the bodies around it: each is a lexical
        // alias of its package's variable there (#21009).
        body_lexicals.extend(
            self.enclosing_package_ours
                .iter()
                .filter(|name| !body_our_names.contains(name.as_str()))
                .cloned(),
        );
        body_lexicals.extend(
            self.local_map
                .keys()
                .filter(|name| !body_our_names.contains(name.as_str()))
                .cloned(),
        );
        // So does a lexical of an enclosing compilation (the program's `my
        // $read` for a class declared in a routine): qualified (`$C::read`),
        // it became no free variable of the declaring routine, which then
        // captured nothing for it, and the statement read whatever the env
        // held under the bare name (#13675).
        body_lexicals.extend(
            self.enclosing_scopes
                .iter()
                .flat_map(|frame| frame.keys())
                .filter(|name| !name.contains("::") && !body_our_names.contains(name.as_str()))
                .cloned(),
        );
        let mut ours = self.enclosing_package_ours.clone();
        ours.extend(body_our_names.iter().cloned());
        let sigilless = Self::sigilless_predecls(body);
        PackageChunkLexicals {
            names: body_lexicals,
            own,
            own_ours: body_our_names,
            ours,
            terms: self
                .package_body_terms
                .iter()
                .cloned()
                .chain(
                    crate::ast::scope_members(body)
                        .filter_map(super::body_scans::lexical_term_storage_name),
                )
                .chain(
                    sigilless
                        .iter()
                        .map(|name| crate::term_names::term_key(name)),
                )
                .collect(),
            sigilless,
        }
    }

    /// Whether a plain statement of a role body is compiled with the role. It
    /// runs in the role's own package. A declaration of another kind (a
    /// `sub`, a `package`, a `use`, a `constant`) registers something for each
    /// composition and is compiled then.
    // Cost: O(n), n = the statements of a declaration group.
    // ast-walkers: allow -- it asks what a statement is, through its groups; an
    // unknown statement keeps running from its AST.
    fn role_statement_compiles_at_declaration(stmt: &Stmt) -> bool {
        match stmt {
            Stmt::VarDecl { constant, .. } => constant.is_none(),
            Stmt::TermDeclGroup(inner) | Stmt::BindGroup(inner) | Stmt::GroupDecl(inner) => {
                inner.iter().all(|stmt| {
                    matches!(stmt, Stmt::SetLine(..) | Stmt::MarkReadonly(..))
                        || Self::role_statement_compiles_at_declaration(stmt)
                })
            }
            Stmt::Assign { .. }
            | Stmt::Expr(_)
            | Stmt::Say(_)
            | Stmt::Put(_)
            | Stmt::Print(_)
            | Stmt::Note(_)
            | Stmt::Call { .. }
            | Stmt::Block(_)
            | Stmt::If { .. }
            | Stmt::For { .. }
            | Stmt::Given { .. }
            | Stmt::While { .. }
            | Stmt::Loop { .. } => true,
            _ => false,
        }
    }

    /// Precompile each deferred role-body statement into a
    /// [`crate::opcode::DeferredBodyOp`] (ADR-0019 D8-1) — reuses D7-4's
    /// `RoleBodyOp::Deferred` raw statements as its input, one op per
    /// `Deferred` entry `crate::opcode::role_body_plan` produces, in the
    /// same order. `package_name` is the role's own qualified name.
    ///
    /// Only a `TypeDecl` op gets a compiled chunk: a nested `class`/`role`
    /// declared directly in the role body always registers under the
    /// role's OWN package regardless of where composition happens (every
    /// consumer's `run_composed_role_deferred_body`/
    /// `run_role_body_for_composition` explicitly overrides
    /// `current_package` to the role's name for exactly this op kind), so
    /// `package_name` is a verified-correct, composition-independent
    /// target. `Plain` deliberately stays `chunk: None` (ADR-0019 D8-2's V1
    /// verification): a `Plain` statement is supposed to run under
    /// whatever package was AMBIENT at the composition call site (a class
    /// declared inside `package Foo { ... does R[Int] ... }` composes with
    /// `Foo` ambient, one composed from the mainline composes with
    /// `GLOBAL` ambient) — that ambient package is a per-composition fact,
    /// not knowable at role-declaration compile time, so freezing it to
    /// the role's own name is simply wrong whenever the statement's own
    /// qualification is package-sensitive. `t/generics-nominalizable-class.t`
    /// caught this: `my package G { class A is Array[T] {} }` (a `Plain`
    /// op) compiled against the role's package resolved `G`/`A` under the
    /// wrong package and broke `G::A` lookups from the composed class's
    /// methods. `TokenRule` already falls back to `raw` for the symmetric
    /// reason (composing-class package, also unknown at role-declaration
    /// time).
    fn compile_role_deferred_body(
        &self,
        body: &[Stmt],
        package_name: &str,
        storage_name: &str,
        params: &[String],
    ) -> Vec<crate::opcode::DeferredBodyOp> {
        let mut plain_lexicals = self.package_chunk_lexicals(body);
        plain_lexicals.names.extend(params.iter().cloned());
        let callable_writes = super::late_writes::unit_writes(body).captured;
        // Tracks the running `Stmt::SetLine` value across the walk, exactly
        // like `class_body_plan` does for a class body's own `token`/`rule`
        // statements — a role's `TokenRule` op carries no line of its own
        // (see `DeferredBodyOp::source_line`), only the `SetLine` marker
        // immediately preceding it in the body does. `RoleBodyOp::Deferred`'s
        // catch-all (D7-4) matches `SetLine` markers too, so they are seen
        // here before the loop below filters them out (along with the
        // `__mutsu_stub_die`/`__mutsu_stub_warn` stub markers) the same way
        // the original `.filter()` did — see that filter's own doc comment,
        // preserved below, for why both must still be dropped from the
        // output.
        let mut decl_line: Option<i64> = None;
        let mut out = Vec::new();
        for op in crate::opcode::role_body_plan(body) {
            let crate::opcode::RoleBodyOp::Deferred { raw, .. } = op else {
                continue;
            };
            if let Stmt::SetLine(line, _) = raw.as_ref() {
                decl_line = Some(*line);
                continue;
            }
            // `walk_role_body`'s own runtime dispatch treats neither a
            // `SetLine` marker (silent skip) nor a stub marker (sets
            // `is_stub_role` instead of deferring) as a deferred statement.
            // Dropping them here keeps `deferred_body_ops` empty exactly when
            // it should be — without it, a method-only role body (no real
            // deferred statement) still produced non-empty
            // `deferred_body_ops` from its `SetLine` markers alone, and
            // D8-2's consumer cutover would then run
            // `run_composed_role_deferred_body`/`run_role_body_for_composition`
            // where baseline's `.is_empty()` early-return skipped it
            // entirely — spuriously calling `bind_type_capture` on every
            // role param (including `&`/`$`-sigil VALUE params it was never
            // meant for) and clobbering a `&f`-typed parameter's env binding
            // with a type object instead of the callable
            // (`t/role-double-parametric-args-distinct.t`'s
            // `role R5[&f] { method v() { f(3) } }` caught this).
            if matches!(
                raw.as_ref(),
                Stmt::Expr(Expr::Call { name, .. })
                    if crate::ast::stub::is_marker(name.as_str())
            ) {
                continue;
            }
            let kind = crate::opcode::classify_deferred_body_op_kind(&raw);
            // A `BEGIN` runs in the role's own package at declaration, so it
            // compiles there too (#21001).
            let chunk = if matches!(
                kind,
                crate::opcode::DeferredBodyOpKind::TypeDecl
                    | crate::opcode::DeferredBodyOpKind::Begin
            ) {
                let is_begin = kind == crate::opcode::DeferredBodyOpKind::Begin;
                // A `BEGIN` reads and writes the declaring scope's lexicals,
                // as a class body statement does, not same-named variables of
                // the role's package.
                let lexicals = if is_begin {
                    self.package_chunk_lexicals(body)
                } else {
                    PackageChunkLexicals::default()
                };
                // A type declared here is registered under the name the role is
                // stored by, which is not the written one for a `my role`.
                let package = if is_begin { package_name } else { storage_name };
                let mut chunk_compiler = self.package_chunk_compiler(
                    package,
                    &std::collections::HashSet::new(),
                    &std::collections::HashMap::new(),
                    &lexicals,
                    None,
                );
                if is_begin {
                    // Also where this unit does not contain the declaration
                    // of such a lexical: the role of an `EVAL`'d string.
                    chunk_compiler.package_runtime_our_names =
                        Some(Self::package_body_our_names(body));
                }
                Some(Self::compile_decl_chunk(
                    chunk_compiler,
                    std::slice::from_ref(raw.as_ref()),
                ))
            } else if Self::role_statement_compiles_at_declaration(&raw) {
                let mut chunk_compiler = self.package_chunk_compiler(
                    package_name,
                    &std::collections::HashSet::new(),
                    &std::collections::HashMap::new(),
                    &plain_lexicals,
                    None,
                );
                chunk_compiler.enter_role_body();
                chunk_compiler.role_type_param_names = params.to_vec();
                chunk_compiler.unit_tail_discards = true;
                // Any other bare variable is a lexical around the role, also
                // where this unit does not contain its declaration (a role
                // the parse registers on its own).
                chunk_compiler.package_runtime_our_names = Some(Self::package_body_our_names(body));
                // A `my` that a closure or a routine of the body writes is
                // declared in a shared cell, as in a class body.
                let shared: Vec<Symbol> =
                    crate::ast::scope_members(std::slice::from_ref(raw.as_ref()))
                        .filter_map(|stmt| match stmt {
                            Stmt::VarDecl {
                                name,
                                is_our: false,
                                ..
                            } if !name.starts_with(['@', '%', '&'])
                                && callable_writes.contains(name) =>
                            {
                                Some(Symbol::intern(name))
                            }
                            _ => None,
                        })
                        .collect();
                if !shared.is_empty() {
                    chunk_compiler
                        .code
                        .named_sub_captures
                        .push((shared, Vec::new()));
                }
                Some(Self::compile_decl_chunk(
                    chunk_compiler,
                    std::slice::from_ref(raw.as_ref()),
                ))
            } else {
                None
            };
            let declared_vars = crate::opcode::deferred_body_op_declared_vars(&raw);
            let source_line = (kind == crate::opcode::DeferredBodyOpKind::TokenRule)
                .then_some(decl_line)
                .flatten();
            let qq_thunk_chunks = match raw.as_ref() {
                Stmt::TokenDecl { params, body, .. } | Stmt::RuleDecl { params, body, .. } => {
                    self.token_decl_qq_thunk_chunks(params, body)
                }
                _ => Vec::new(),
            };
            out.push(crate::opcode::DeferredBodyOp {
                kind,
                chunk,
                declared_vars,
                source_line,
                qq_thunk_chunks,
                raw: *raw,
            });
        }
        out
    }

    /// Precompile each `does`/`hides`/`is hidden` clause of a role's own body
    /// into a typed [`crate::opcode::RoleParentOp`] (ADR-0019 D7-3), one per
    /// `DoesDecl` statement in source order after the same `SyntheticBlock`
    /// flatten `compile_role_attr_decls` uses — `walk_role_body` flattens
    /// identically, so the runtime cursor and this vec stay aligned. The
    /// parser folds `does`/`is Parent`/`hides` clauses from the role header
    /// (and the `is hidden` trait) into synthetic `DoesDecl` statements
    /// prepended to the body; a `hides Parent` clause contributes two
    /// statements (the plain parent, then the `__mutsu_role_hides__` marker),
    /// which this precompute turns into two typed ops rather than collapsing
    /// them, preserving the walk's exact statement-by-statement shape.
    fn compile_role_parent_ops(&self, body: &[Stmt]) -> Vec<crate::opcode::RoleParentOp> {
        crate::ast::scope_members(body)
            .filter_map(|stmt| match stmt {
                Stmt::DoesDecl {
                    name,
                    args,
                    from_is,
                    ..
                } => {
                    let name_str = name.resolve();
                    if name_str == "__mutsu_role_hidden__" {
                        return Some(crate::opcode::RoleParentOp {
                            name: Symbol::intern(""),
                            hides: false,
                            hidden: true,
                            args: None,
                            from_is: false,
                        });
                    }
                    if let Some(hidden_name) = name_str.strip_prefix("__mutsu_role_hides__") {
                        return Some(crate::opcode::RoleParentOp {
                            name: Symbol::intern(hidden_name),
                            hides: true,
                            hidden: false,
                            args: None,
                            from_is: false,
                        });
                    }
                    Some(crate::opcode::RoleParentOp {
                        name: *name,
                        hides: false,
                        hidden: false,
                        args: args.as_ref().map(|exprs| {
                            exprs
                                .iter()
                                .map(|e| self.compile_decl_trait_arg(e))
                                .collect()
                        }),
                        from_is: *from_is,
                    })
                }
                _ => None,
            })
            .collect()
    }

    /// Precompile a full `CompiledAttrDecl` for each attribute a role body
    /// declares (ADR-0019 D2b remainder), keyed by attribute name — see
    /// `compile_class_attr_decls`. Mirrors `role_body_prescan`'s scope-member
    /// `SyntheticBlock` flatten, adds the ones nested in a block or routine as
    /// the class side does, and includes class-level
    /// (`our`/`my`) attributes, unlike the class side: `role_body_has_decl`
    /// handles both kinds through the same arm. Precompiles `is default(...)`/
    /// `default`/`where_constraint` the same way the class side does
    /// (ADR-0019 D2c-4) — role attribute defaults reference the role's type
    /// parameters as ordinary env variables bound before evaluation, not as
    /// AST substitution, so a single compile-time chunk is sound regardless
    /// of which concrete class later composes this role (confirmed by the
    /// D2c research pass).
    fn compile_role_attr_decls(
        &self,
        body: &[Stmt],
    ) -> Vec<(Symbol, crate::opcode::CompiledAttrDecl)> {
        let mut nested = Vec::new();
        crate::opcode::collect_nested_has_decl_stmts(body, &mut nested);
        crate::ast::scope_members(body)
            .chain(nested)
            .filter_map(|stmt| match stmt {
                Stmt::HasDecl { name, .. } => Some((
                    *name,
                    crate::opcode::CompiledAttrDecl::from_stmt(
                        stmt,
                        self.compile_attr_decl_chunks(stmt),
                    ),
                )),
                _ => None,
            })
            .collect()
    }
}

/// The names a statement chunk of a package body resolves as lexicals
/// ([`Compiler::package_body_lexicals`]), and the `our` names of that body and
/// the bodies around it, which a body nested in it resolves as lexicals too
/// ([`Compiler::enclosing_package_ours`]).
#[derive(Default)]
pub(super) struct PackageChunkLexicals {
    pub(super) names: std::collections::HashSet<String>,
    /// Those of `names` that the body itself declares.
    pub(super) own: std::collections::HashSet<String>,
    /// Those of `ours` that the body itself declares.
    pub(super) own_ours: std::collections::HashSet<String>,
    pub(super) ours: std::collections::HashSet<String>,
    /// The body's own sigilless variables (`my \v`). Its `our` constants need no
    /// entry: the package store holds them under a term key (`P::\x`), beside
    /// an `our $x`.
    pub(super) sigilless: Vec<String>,
    /// The constants and sigilless variables of the body and the bodies around
    /// it, as they are stored ([`Compiler::package_body_terms`]).
    pub(super) terms: std::collections::HashSet<String>,
}

/// The names some code mentions, without the sigil of a code variable.
#[derive(Default)]
struct NamesIn(std::collections::HashSet<String>);

impl<'ast> crate::ast_visit::Visit<'ast> for NamesIn {
    fn visit_name(&mut self, name: &str, _kind: crate::ast_visit::NameKind) {
        self.0.insert(name.trim_start_matches('&').to_string());
    }
}
