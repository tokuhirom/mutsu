use super::*;
use crate::symbol::Symbol;
use crate::value::ValueMap;

/// Which enclosing lexical scope an `OUTER::` / `OUTERS::` access names
/// (packages.rakudoc: "OUTER  Symbols in the next outer lexical scope" /
/// "OUTERS  Symbols in any outer lexical scope").
pub enum OuterStash {
    /// `OUTER::` (chained: `OUTER::OUTER::` is depth 2) -- exactly `depth` scopes out.
    At(usize),
    /// `OUTERS::` -- the innermost enclosing scope that declares the name.
    Any,
    /// `UNIT::` -- the outermost scope of the compilation unit.
    Unit,
}

/// Snapshot of the compiler's lexical-scope-sensitive state, saved on block
/// entry and restored on block exit.
#[derive(Clone)]
pub(super) struct LexicalScopeSnapshot {
    /// The `OwnMatchVar` op around the block (`own_match_var.rs`).
    pub(super) own_match_var: Option<usize>,
    dynamic_scope_all: bool,
    /// Whether this push raised `Compiler::decl_scope_depth`.
    owns_decls: bool,
    /// `use variables :D/:U` is lexical: one inside the entered block stops
    /// applying when it exits (see `Compiler::variables_pragma`).
    variables_pragma: Option<&'static str>,
    dynamic_scope_names: Option<std::collections::HashSet<String>>,
    /// The types of the variables a `:=` checks: a `my Str $n := ...` in the
    /// entered block says nothing of the `$n` around it.
    rebindable_typed_params: std::collections::HashMap<String, (String, Option<u32>)>,
    user_listop_shadows: std::collections::HashSet<String>,
    /// ADR-0110 §3.3: the TRIR routines a call site may resolve statically.
    /// A `my sub` declared inside the entered block is lexical to it, so its
    /// chunk must stop being resolvable when the block exits — otherwise a
    /// LATER same-named routine's call site would be linked to the inner
    /// block's body (pinned by `t/vm/codegen/adr0110-trir-differential.t`'s
    /// sibling, `t/routines/lexical-sub-shadow-static-link.t`).
    trir_routines: std::collections::HashMap<(String, usize), (crate::symbol::Symbol, u64)>,
    /// ADR-19656: the enclosing scope's forward-link record, set aside while
    /// the entered block collects its own.
    trir_forward: super::trir_forward::TrirForwardScope,
    /// See [`crate::compiler::Compiler`]'s `provably_bare_receiver_vars` field
    /// doc — cloned rather than reset so a nested block still sees an outer
    /// `:=`-bound/`Seq`-holding variable's fact, and restored on exit so a
    /// shadowing declaration inside the block cannot leak out.
    provably_bare_receiver_vars: std::collections::HashSet<String>,
    constant_vars_in_scope: std::collections::HashSet<String>,
    lexical_type_shadows: std::collections::HashSet<String>,
    types_over_terms: std::collections::HashSet<String>,
    /// How many entries `Compiler::hidden_terms` had.
    hidden_terms: usize,
    use_declared_names: std::collections::HashSet<String>,
    lexical_types_in_scope: std::collections::HashSet<String>,
    constant_vars_current_scope: std::collections::HashSet<String>,
    constant_values: ValueMap,
    /// The `constant T = Type` aliases: one the entered block declares is
    /// its own (#21605).
    type_aliases: std::collections::HashMap<String, String>,
    my_vars_current_scope: std::collections::HashSet<String>,
    lexical_roles_current_scope: std::collections::HashSet<(Symbol, bool)>,
    bound_vars_current_scope: std::collections::HashSet<String>,
    assigned_my_vars: std::collections::HashSet<String>,
    /// The declared types of the enclosing scope's variables
    /// (`Compiler::local_types`), restored on exit so an inner block's
    /// declaration, typed or untyped, stops shadowing them (#21120). `None`
    /// for a push that owns no declarations.
    local_types: Option<std::collections::HashMap<String, String>>,
    /// `Compiler::native_views`, likewise.
    native_views: std::collections::HashMap<String, String>,
    class_names_current_scope: std::collections::HashSet<String>,
    type_names_current_scope:
        std::collections::HashMap<(String, String), super::type_redeclaration::TypeDeclKind>,
    lexical_class_names_current_scope: std::collections::HashSet<String>,
    qualified_class_names_current_scope: std::collections::HashSet<String>,
    accessed_dynamic_vars: std::collections::HashSet<String>,
    hoisted_dynamic_decls: std::collections::HashSet<String>,
    /// True when this push left `accessed_dynamic_vars` untouched (a
    /// transparent synthetic-wrapper inlining, not a real scope) — see
    /// `push_dynamic_scope_lexical`. The matching pop must then also leave it
    /// untouched, discarding any reads recorded WHILE this frame was open
    /// would wrongly un-track them from the enclosing real scope.
    accessed_dynamic_vars_transparent: bool,
}

impl Compiler {
    fn normalize_dynamic_scope_name(name: &str) -> String {
        name.trim_start_matches(['$', '@', '%', '&']).to_string()
    }

    pub(super) fn push_dynamic_scope_lexical(&mut self) -> LexicalScopeSnapshot {
        // Enter a fresh local-slot scope frame (§1.4 groundwork; inert today —
        // `declare_local` still shares the outer slot for a nested `my $x`).
        self.push_local_scope();
        // Consumed one-shot: when set, THIS push must not reset
        // `accessed_dynamic_vars` — see the field's doc comment. Used only by
        // the recursive `compile_block_inline` call that inlines a
        // `Stmt::SyntheticBlock`'s body in tail position, which is not a real
        // lexical scope.
        let dynamic_reads_transparent =
            std::mem::take(&mut self.next_dynamic_scope_inline_transparent);
        // Neither an inlined `SyntheticBlock` nor a desugar's `DoBlock` owns
        // the declarations compiled in it (see `decl_scope_depth`).
        let owns_decls =
            !dynamic_reads_transparent && !std::mem::take(&mut self.next_scope_decl_transparent);
        let source_block = std::mem::take(&mut self.next_scope_is_source_block);
        if owns_decls {
            self.decl_scope_depth += 1;
        } else {
            // A desugar's scope is no block: the routines it declares are
            // the enclosing scope's (ADR-20766 leaves them alone).
            self.decl_transparent_levels.push(self.local_scopes.len());
            if !source_block {
                self.mark_scope_no_block();
            }
        }
        // `std::mem::take` resets the current-scope constant set: the entered
        // block starts with no constants of its own, so an inner `constant X`
        // may legitimately shadow an outer one without being a redeclaration.
        LexicalScopeSnapshot {
            own_match_var: None,
            dynamic_scope_all: self.dynamic_scope_all,
            variables_pragma: self.variables_pragma,
            dynamic_scope_names: self.dynamic_scope_names.clone(),
            rebindable_typed_params: self.rebindable_typed_params.clone(),
            user_listop_shadows: self.user_listop_shadows.clone(),
            trir_routines: self.trir_routines.clone(),
            trir_forward: self.trir_forward_enter(),
            provably_bare_receiver_vars: self.provably_bare_receiver_vars.clone(),
            constant_vars_in_scope: self.constant_vars_in_scope.clone(),
            lexical_type_shadows: self.lexical_type_shadows.clone(),
            types_over_terms: self.types_over_terms.clone(),
            hidden_terms: self.hidden_terms.len(),
            use_declared_names: self.use_declared_names.clone(),
            lexical_types_in_scope: self.lexical_types_in_scope.clone(),
            constant_vars_current_scope: std::mem::take(&mut self.constant_vars_current_scope),
            // Inlinable constant values follow the same lifecycle: one declared
            // inside the entered block stops being inlined once it exits (it is
            // then reached as an `our`-scoped package symbol), and an inner
            // constant may shadow an outer one for the block's duration.
            constant_values: self.constant_values.clone(),
            type_aliases: self.type_aliases.clone(),
            // The entered block starts with no `my` vars of its own, so a same-named
            // `my` inside it shadows (rather than redeclares) an outer one.
            my_vars_current_scope: std::mem::take(&mut self.my_vars_current_scope),
            lexical_roles_current_scope: std::mem::take(&mut self.lexical_roles_current_scope),
            bound_vars_current_scope: std::mem::take(&mut self.bound_vars_current_scope),
            assigned_my_vars: std::mem::take(&mut self.assigned_my_vars),
            local_types: owns_decls.then(|| self.local_types.clone()),
            native_views: self.native_views.clone(),
            // Likewise a same-named class inside an inner block shadows rather
            // than redeclares the outer one.
            class_names_current_scope: std::mem::take(&mut self.class_names_current_scope),
            type_names_current_scope: std::mem::take(&mut self.type_names_current_scope),
            lexical_class_names_current_scope: std::mem::take(
                &mut self.lexical_class_names_current_scope,
            ),
            qualified_class_names_current_scope: std::mem::take(
                &mut self.qualified_class_names_current_scope,
            ),
            // The entered block starts with no dynamic-var reads recorded of
            // its own: X::Dynamic::Postdeclaration must only fire for a `my
            // $*x` that follows an earlier read of `$*x` in the SAME block —
            // an outer or sibling scope's read is irrelevant (and a read
            // inside a NESTED block that this block encloses is discarded
            // when that nested block's scope pops, so it never leaks back
            // out to a later declaration here either).
            //
            // When `dynamic_reads_transparent` is set, this push is inlining a
            // synthetic wrapper rather than entering a real scope, so leave
            // `self.accessed_dynamic_vars` untouched entirely (not even
            // cloned into the snapshot — the matching pop skips restoring it,
            // see `accessed_dynamic_vars_transparent`).
            accessed_dynamic_vars: if dynamic_reads_transparent {
                std::collections::HashSet::new()
            } else {
                std::mem::take(&mut self.accessed_dynamic_vars)
            },
            hoisted_dynamic_decls: if dynamic_reads_transparent {
                std::collections::HashSet::new()
            } else {
                std::mem::take(&mut self.hoisted_dynamic_decls)
            },
            accessed_dynamic_vars_transparent: dynamic_reads_transparent,
            owns_decls,
        }
    }

    pub(super) fn pop_dynamic_scope_lexical(&mut self, saved: LexicalScopeSnapshot) {
        if let Some(idx) = saved.own_match_var {
            self.code.patch_own_match_var_body_end(idx);
        }
        // Drop the exiting block's local-slot scope frame (§1.4 groundwork).
        self.pop_local_scope();
        if saved.owns_decls {
            self.rebindable_typed_params = saved.rebindable_typed_params;
            self.decl_scope_depth -= 1;
        } else {
            self.decl_transparent_levels.pop();
        }
        self.dynamic_scope_all = saved.dynamic_scope_all;
        self.variables_pragma = saved.variables_pragma;
        self.dynamic_scope_names = saved.dynamic_scope_names;
        self.user_listop_shadows = saved.user_listop_shadows;
        self.trir_routines = saved.trir_routines;
        self.trir_forward_exit(saved.trir_forward, saved.owns_decls);
        self.provably_bare_receiver_vars = saved.provably_bare_receiver_vars;
        // Constants declared inside the exiting block are `our`-scoped: they stay
        // installed in the package, but their lexical local slot is no longer
        // valid, so drop them from the in-scope set. Subsequent bare-word access
        // then resolves them via GetBareWord (package/global lookup).
        self.constant_vars_in_scope = saved.constant_vars_in_scope;
        self.lexical_type_shadows = saved.lexical_type_shadows;
        self.types_over_terms = saved.types_over_terms;
        if saved.owns_decls {
            self.restore_hidden_terms(saved.hidden_terms);
        }
        self.use_declared_names = saved.use_declared_names;
        self.lexical_types_in_scope = saved.lexical_types_in_scope;
        self.constant_vars_current_scope = saved.constant_vars_current_scope;
        self.constant_values = saved.constant_values;
        self.type_aliases = saved.type_aliases;
        self.my_vars_current_scope = saved.my_vars_current_scope;
        self.lexical_roles_current_scope = saved.lexical_roles_current_scope;
        self.bound_vars_current_scope = saved.bound_vars_current_scope;
        self.assigned_my_vars = saved.assigned_my_vars;
        if let Some(local_types) = saved.local_types {
            self.local_types = local_types;
            self.native_views = saved.native_views;
        }
        self.class_names_current_scope = saved.class_names_current_scope;
        self.type_names_current_scope = saved.type_names_current_scope;
        self.lexical_class_names_current_scope = saved.lexical_class_names_current_scope;
        self.qualified_class_names_current_scope = saved.qualified_class_names_current_scope;
        // A transparent push (see `push_dynamic_scope_lexical`) never touched
        // `accessed_dynamic_vars`, so the matching pop must not touch it
        // either — restoring the (empty, unused) snapshot value here would
        // wrongly erase any reads recorded while this frame was "open".
        if !saved.accessed_dynamic_vars_transparent {
            self.accessed_dynamic_vars = saved.accessed_dynamic_vars;
            self.hoisted_dynamic_decls = saved.hoisted_dynamic_decls;
        }
    }

    /// Record a `use variables :D/:U/:_` statement for the rest of the
    /// enclosing lexical scope (see `Compiler::variables_pragma`). The parser
    /// has already rejected every other argument shape.
    pub(super) fn apply_variables_pragma_stmt(&mut self, arg: Option<&Expr>) {
        self.variables_pragma = match arg {
            Some(Expr::Literal(lit)) => match lit.view() {
                crate::ast::LitView::Str(":D") => Some(":D"),
                crate::ast::LitView::Str(":U") => Some(":U"),
                _ => None,
            },
            _ => None,
        };
    }

    /// The constraint a typed variable declaration carries once an active
    /// `use variables :D/:U` adds its implicit smiley (`Int` -> `Int:D`), or
    /// `None` when the pragma leaves the declaration as written: no pragma,
    /// an explicit smiley already (`Int:_` / `Int:U` win over the pragma),
    /// an `our`/sigilless/`&` declaration, a `constant`, or an object-hash key
    /// shape. Untyped lexical variables acquire `Any:D` or `Any:U`.
    ///
    /// Applied by every `Stmt::VarDecl` compile path before it emits anything,
    /// so the declaration's `TypeCheck`, its persisted `SetVarType` constraint
    /// and the slot's baked store constraint all agree — a later `$x = Nil`
    /// is then checked against `Int:D` (#9990).
    pub(super) fn variables_pragma_constraint(
        &self,
        name: &str,
        is_our: bool,
        type_constraint: Option<&str>,
        constant: Option<crate::ast::ConstantSigil>,
    ) -> Option<String> {
        let smiley = self.variables_pragma?;
        if constant.is_some() {
            return None;
        }
        let tc = match type_constraint {
            Some(tc) => tc,
            None if !is_our && !name.starts_with('&') && !self.sigilless_locals.contains(name) => {
                "Any"
            }
            None => return None,
        };
        if crate::value::missing_param::strip_type_smiley(tc)
            .1
            .is_some()
            || tc.starts_with("::")
            || tc.contains('{')
            || crate::native_types::is_native_type_name(tc)
        {
            return None;
        }
        Some(format!("{tc}{smiley}"))
    }

    pub(super) fn apply_dynamic_scope_pragma(&mut self, arg: Option<&Expr>) {
        match arg {
            None => {
                self.dynamic_scope_all = true;
                self.dynamic_scope_names = None;
            }
            Some(Expr::ArrayLiteral(items)) => {
                let mut names = std::collections::HashSet::new();
                for item in items {
                    if let Expr::Literal(lit) = item
                        && let crate::ast::LitView::Str(s) = lit.view()
                    {
                        names.insert(Self::normalize_dynamic_scope_name(s));
                    }
                }
                self.dynamic_scope_all = false;
                self.dynamic_scope_names = Some(names);
            }
            Some(Expr::Literal(lit)) if matches!(lit.view(), crate::ast::LitView::Str(_)) => {
                let mut names = std::collections::HashSet::new();
                if let crate::ast::LitView::Str(s) = lit.view() {
                    names.insert(Self::normalize_dynamic_scope_name(s));
                }
                self.dynamic_scope_all = false;
                self.dynamic_scope_names = Some(names);
            }
            Some(_) => {
                self.dynamic_scope_all = false;
                self.dynamic_scope_names = Some(std::collections::HashSet::new());
            }
        }
    }

    /// Check if a variable name is a dynamic variable with a package-like name (contains ::).
    pub(super) fn is_dynamic_package_var(name: &str) -> bool {
        let stripped = name.trim_start_matches(['$', '@', '%', '&']);
        if let Some(after_star) = stripped.strip_prefix('*') {
            after_star.contains("::")
        } else {
            false
        }
    }

    /// Whether `name` (an internal `*`-prefixed dynamic var name, e.g. `*TOLERANCE`)
    /// is a built-in dynamic variable provided by the runtime. Built-in dynamics are
    /// always "declared" by the setting, so reading one and *then* shadowing it with
    /// a `my $*X` is legal and must NOT trip X::Dynamic::Postdeclaration (which only
    /// applies to a genuinely user-declared dynamic used before its declaration).
    ///
    /// The whitelist itself lives in `crate::compile_shared::is_builtin_dynamic_var`,
    /// shared with the VM's read-side X::Dynamic::NotFound check, so it cannot drift
    /// between compile time and run time.
    pub(super) fn is_builtin_dynamic_var(name: &str) -> bool {
        crate::compile_shared::is_builtin_dynamic_var(name)
    }

    /// Emit X::Dynamic::Package error for a dynamic variable with :: in name.
    pub(super) fn emit_dynamic_package_error(&mut self, name: &str) {
        let symbol = Self::dynamic_var_symbol(name);
        let mut attrs = std::collections::HashMap::new();
        attrs.insert("symbol".to_string(), Value::str(symbol));
        let err = Value::make_instance(Symbol::intern("X::Dynamic::Package"), attrs);
        let idx = self.code.add_constant(err);
        self.code.emit(OpCode::LoadConst(idx));
        self.code.emit(OpCode::Die {
            user_throw: false,
            list_arg: false,
        });
    }

    /// Compile a `Stmt::SyntheticBlock`'s already-flattened inner statements
    /// inline, transparently to dynamic-var read tracking.
    ///
    /// A `Stmt::SyntheticBlock` is a parser wrapper (e.g. the `[MarkReadonly,
    /// VarDecl]` shape of a `:=` bind, a sigilless-readonly mark, a bound
    /// array-len marker, or a destructuring collector) -- never a real Raku
    /// lexical scope. Its direct, non-tail dispatch in `compile_stmt` already
    /// inlines its statements with no scope push/pop at all; a tail-position
    /// dispatch site that recurses into `compile_block_inline` to get
    /// "declare and yield the value" semantics must therefore tell that
    /// recursive call's own `push_dynamic_scope_lexical` not to reset
    /// `accessed_dynamic_vars`, or an earlier dynamic-var read in the
    /// enclosing (real) block becomes invisible to the wrapped declaration's
    /// own `X::Dynamic::Postdeclaration` check. Every call site that inlines a
    /// `SyntheticBlock` in tail/expression position should go through this
    /// helper rather than calling `compile_block_inline` directly, so a
    /// future call site cannot silently reintroduce that gap.
    pub(super) fn compile_synthetic_block_inline(&mut self, inner: &[Stmt]) {
        self.next_dynamic_scope_inline_transparent = true;
        self.compile_block_inline(inner);
    }

    /// The value of a statement sequence that ends its block: the list of the
    /// variables for a grouped or comma-separated declaration
    /// (`sub f { my ($x, $y) }` answers `(Any, Any)`), the value of the last
    /// statement for every other sequence.
    // Cost: O(n), n = size of `stmt`.
    pub(super) fn compile_sequence_value(&mut self, stmt: &Stmt) {
        match stmt {
            Stmt::GroupDecl(decls) => self.compile_declared_list(decls),
            crate::ast::sequence!(inner) => self.compile_synthetic_block_inline(inner),
            _ => unreachable!("only called for a statement sequence"),
        }
    }

    /// Runs the declarations `decls` in the enclosing scope and leaves the list
    /// of their variables.
    // Cost: O(n), n = size of `decls`.
    pub(super) fn compile_declared_list(&mut self, decls: &[Stmt]) {
        let mut values = Vec::with_capacity(decls.len());
        for stmt in decls {
            match stmt {
                Stmt::VarDecl { name, .. } => {
                    self.compile_stmt(stmt);
                    values.push(crate::ast::signature_decl::declared_var_read(name));
                }
                // The read of a variable declared ahead of the statement.
                Stmt::Expr(read) => values.push(read.clone()),
                // The expansion's source-form record emits nothing.
                _ => {}
            }
        }
        self.compile_expr(&Expr::ArrayLiteral(values));
    }

    /// Check a dynamic-variable declaration (`my $*x` / `my $*x := ...`) for the
    /// two compile-time errors that apply to it -- X::Dynamic::Package (a
    /// package-like name) and X::Dynamic::Postdeclaration (the SAME name was
    /// already read earlier in this exact lexical block, per
    /// `accessed_dynamic_vars`'s scoped lifecycle -- see
    /// `push_dynamic_scope_lexical`). Emits the error and returns `true` when
    /// one applies, so the caller can stop compiling this declaration; returns
    /// `false` (emitting nothing) otherwise.
    ///
    /// Shared between the ordinary `Stmt::VarDecl` compile arm and the
    /// block-final (tail-position) `VarDecl` arm in `compile_block_inline` --
    /// the latter is a separate, hand-inlined compile path (needed so a
    /// block-final declaration yields its value) that must not silently skip
    /// these checks just because the declaration is the block's last
    /// statement.
    pub(super) fn check_dynamic_var_decl_errors(&mut self, name: &str) -> bool {
        if Self::is_dynamic_package_var(name) {
            self.emit_dynamic_package_error(name);
            return true;
        }
        if name.starts_with('*')
            && self.accessed_dynamic_vars.contains(name)
            && !Self::is_builtin_dynamic_var(name)
        {
            let symbol = Self::dynamic_var_symbol(name);
            let mut attrs = std::collections::HashMap::new();
            attrs.insert("symbol".to_string(), Value::str(symbol));
            let err = Value::make_instance(Symbol::intern("X::Dynamic::Postdeclaration"), attrs);
            let idx = self.code.add_constant(err);
            self.code.emit(OpCode::LoadConst(idx));
            self.code.emit(OpCode::Die {
                user_throw: false,
                list_arg: false,
            });
            return true;
        }
        self.hoisted_dynamic_decls.remove(name);
        false
    }

    /// If `name` is a `sub`/`multi sub` declaration of a reserved special-form
    /// operator (one handled directly by the compiler grammar and not
    /// user-overridable), return an X::Syntax::Extension::SpecialForm error value
    /// carrying `category` and `opname`. Returns None for any normal operator
    /// (e.g. `infix:<+>`) or non-operator sub name.
    ///
    /// The reserved set matches Rakudo: `infix:<=>` (assignment), `infix:<:=>`
    /// and `infix:<::=>` (bind), `infix:<~~>` (smartmatch), `prefix:<|>` (flatten).
    pub(super) fn check_special_form_override(name: &str) -> Option<Value> {
        // Split `<category>:<...op...>` into the category and the delimited op.
        let (category, rest) = name.split_once(':')?;
        if !matches!(
            category,
            "prefix" | "infix" | "postfix" | "circumfix" | "postcircumfix"
        ) {
            return None;
        }
        // Strip the angle/French-quote delimiters around the operator name.
        let opname = rest
            .strip_prefix('<')
            .and_then(|s| s.strip_suffix('>'))
            .or_else(|| {
                rest.strip_prefix('\u{ab}')
                    .and_then(|s| s.strip_suffix('\u{bb}'))
            })?
            .trim();
        let reserved = match category {
            "infix" => matches!(opname, "=" | ":=" | "::=" | "~~"),
            "prefix" => opname == "|",
            _ => false,
        };
        if !reserved {
            return None;
        }
        let msg = format!(
            "Cannot override {} operator '{}', as it is a special form handled directly by the compiler",
            category, opname
        );
        let mut attrs = std::collections::HashMap::new();
        attrs.insert("category".to_string(), Value::str(category.to_string()));
        attrs.insert("opname".to_string(), Value::str(opname.to_string()));
        attrs.insert("message".to_string(), Value::str(msg));
        Some(Value::make_instance(
            Symbol::intern("X::Syntax::Extension::SpecialForm"),
            attrs,
        ))
    }

    /// Reconstruct the full symbol name (with sigil) from the internal name.
    pub(super) fn dynamic_var_symbol(name: &str) -> String {
        // If name starts with a sigil (@, %, &), it already has the sigil
        if name.starts_with('@') || name.starts_with('%') || name.starts_with('&') {
            name.to_string()
        } else if name.starts_with('*') {
            // $* variable — sigil $ was stripped
            format!("${}", name)
        } else {
            format!("${}", name)
        }
    }

    pub(super) fn var_is_dynamic(&self, name: &str) -> bool {
        if self.dynamic_scope_all {
            return true;
        }
        let Some(names) = &self.dynamic_scope_names else {
            return false;
        };
        names.contains(&Self::normalize_dynamic_scope_name(name))
    }

    /// Parse CALLER:: prefix(es) from a variable name.
    /// Returns (bare_name, depth) where depth is the number of CALLER:: levels.
    /// E.g. "CALLER::a" -> ("a", 1), "CALLER::CALLER::a" -> ("a", 2).
    pub fn parse_caller_prefix(name: &str) -> Option<(String, usize)> {
        let mut remaining = name;
        let mut depth = 0;
        while let Some(rest) = remaining.strip_prefix("CALLER::") {
            depth += 1;
            remaining = rest;
        }
        if depth > 0 {
            Some((remaining.to_string(), depth))
        } else {
            None
        }
    }

    /// Parse CALLERS:: prefix(es), the twin of [`Self::parse_caller_prefix`].
    /// "CALLERS::a" -> ("a", 1), "CALLERS::CALLERS::a" -> ("a", 2).
    ///
    /// `CALLERS::` differs from `CALLER::` only for a `$*`-twigil dynamic name,
    /// which it cascades outward through the whole caller chain; a plain (non-
    /// twigil) name resolves to the exact frame at `depth`, identically to
    /// `CALLER::` (raku, 2026-07-17: a non-twigil `is dynamic` lexical two callers
    /// out is NOT found by `$CALLERS::`). The `depth`/`cascade` split is decided by
    /// the caller from the returned bare name's twigil.
    pub fn parse_callers_prefix(name: &str) -> Option<(String, usize)> {
        let mut remaining = name;
        let mut depth = 0;
        while let Some(rest) = remaining.strip_prefix("CALLERS::") {
            depth += 1;
            remaining = rest;
        }
        if depth > 0 {
            Some((remaining.to_string(), depth))
        } else {
            None
        }
    }

    /// Whether a `CALLERS::` bare name cascades: true for a `$*`-twigil dynamic
    /// name (the sigil already stripped, so it begins with `*`), false otherwise.
    pub fn callers_name_cascades(bare: &str) -> bool {
        bare.starts_with(['*', '&'])
    }

    /// Which lexical-scope walk an `OUTER::` / `OUTERS::` / `UNIT::` pseudo-stash
    /// names.
    /// Returns `None` for any other stash (`MY::`, `CORE::`, a real package, ...).
    pub fn parse_outer_stash(stash: &str) -> Option<OuterStash> {
        if let Some((rest, depth)) = Self::parse_outer_prefix(stash)
            && rest.is_empty()
        {
            return Some(OuterStash::At(depth));
        }
        if Self::parse_outers_prefix(stash).is_some_and(|rest| rest.is_empty()) {
            return Some(OuterStash::Any);
        }
        if stash == "UNIT::" {
            return Some(OuterStash::Unit);
        }
        None
    }

    /// Parse a single `OUTERS::` prefix from a variable name, returning the bare
    /// name. Unlike `OUTER::`, `OUTERS::` does not chain: it already means "any
    /// outer scope", so raku reports `$OUTERS::OUTERS::y` as Nil. Stripping only
    /// the one prefix reproduces that -- the leftover `OUTERS::y` is not a
    /// declared name anywhere, so the lookup misses.
    pub fn parse_outers_prefix(name: &str) -> Option<String> {
        name.strip_prefix("OUTERS::").map(str::to_string)
    }

    /// Parse `OUTER::` / `OUTER::OUTER::` prefix from a variable name.
    /// Returns (bare_name, depth) where depth is the number of OUTER:: prefixes.
    pub fn parse_outer_prefix(name: &str) -> Option<(String, usize)> {
        let mut remaining = name;
        let mut depth = 0;
        while let Some(rest) = remaining.strip_prefix("OUTER::") {
            depth += 1;
            remaining = rest;
        }
        if depth > 0 {
            Some((remaining.to_string(), depth))
        } else {
            None
        }
    }
}
