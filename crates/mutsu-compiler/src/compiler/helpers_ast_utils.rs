use super::lexical_type_shells::TypeShell;
use super::*;
use crate::ast::LvaluePeel;
use crate::ast_visit::Visit;

/// Whether `stmt` declares an ordinary `my regex` / `my token` / `my rule`,
/// which ends with the scope it is written in, as a `sub` does.
// Cost: O(1).
pub(super) fn is_lexical_rule_decl(stmt: &Stmt) -> bool {
    matches!(
        stmt,
        Stmt::TokenDecl {
            multi: false,
            is_my: true,
            is_export: false,
            ..
        } | Stmt::RuleDecl {
            multi: false,
            is_my: true,
            is_export: false,
            ..
        }
    )
}

#[derive(Default)]
struct SigillessPredecls<'a> {
    names: Vec<&'a str>,
}

impl<'a> Visit<'a> for SigillessPredecls<'a> {
    fn visit_stmt(&mut self, stmt: &'a Stmt) {
        match stmt {
            Stmt::VarDecl { name, marks, .. } if marks.sigilless_decl => {
                self.names.push(name);
            }
            // A sigilless declaration comes in a one-statement group (a
            // `BindGroup` when it binds a container) with no lexical scope of
            // its own.
            Stmt::TermDeclGroup(inner) => self.visit_stmts(inner),
            // `my (\a, \b) := (1, 2)`: one step for each name.
            Stmt::DestructureGroup(inner) => self.visit_stmts(inner),
            Stmt::BindGroup(inner)
                if crate::ast::sigilless_decl::is_single_statement_wrapper(inner) =>
            {
                self.visit_stmts(inner);
            }
            _ => {}
        }
    }
}

impl Compiler {
    /// The sigilless variables (`my \v`, and a constant that aliases one)
    /// `stmts` declares at its own top level.
    // Cost: O(n), n = the statements.
    pub(super) fn sigilless_predecls(stmts: &[Stmt]) -> Vec<String> {
        let mut sigilless = SigillessPredecls::default();
        sigilless.visit_stmts(stmts);
        let mut names: Vec<String> = sigilless.names.into_iter().map(str::to_string).collect();
        names.extend(Self::aliasing_term_constants(stmts).map(str::to_string));
        names
    }

    /// Whether a `VarDecl`'s RHS is the *parser-synthesized* default for its
    /// sigil rather than a user-written initializer: `Literal(Nil)` for
    /// `$`/`&`, an empty `Literal(Array)` for `@`, and an empty `Expr::Hash`
    /// for `%`.
    ///
    /// The shape alone does not settle it — `my @a = ()` parses to the same
    /// empty `Literal(Array)` — so every caller must also check that the
    /// declaration does NOT set `has_initializer`. What
    /// this predicate answers is only "could this be the synthesized default",
    /// which is what both the `my` redeclaration no-op and the `our`
    /// value-preserving load need.
    pub fn is_synthesized_decl_default(expr: &Expr) -> bool {
        match expr {
            Expr::Literal(lit) => match lit.view() {
                crate::ast::LitView::Nil => true,
                crate::ast::LitView::Array { empty } => empty,
                _ => false,
            },
            Expr::Hash(pairs, _) => pairs.is_empty(),
            _ => false,
        }
    }

    /// A declaration: a method call on it goes through the variable it
    /// declares.
    pub(super) fn is_dostmt_vardecl(expr: &Expr) -> bool {
        matches!(expr, Expr::DoStmt(s) if matches!(
            crate::ast::decl_compound_assign::declared(s).unwrap_or(s),
            Stmt::VarDecl { .. }))
    }

    /// The scalar an assignment expression `($x = EXPR)` / `($ = EXPR)`
    /// writes, when `expr` is one (parenthesized or not). Its result is that
    /// scalar's container, so a method called on it that mutates its
    /// receiver (`($x = "ab").subst-mutate(...)`) writes the scalar, as in
    /// rakudo. Array/hash/code targets and binds are not reported.
    // Cost: O(d), d = nesting depth of the parentheses.
    pub(super) fn assigned_scalar_name(expr: &Expr) -> Option<&str> {
        let mut expr = expr;
        while let Expr::Grouped(inner) = expr {
            expr = inner;
        }
        match expr {
            Expr::AssignExpr {
                name,
                is_bind: false,
                ..
            } if !name.starts_with(['@', '%', '&']) && !name.contains("::") => Some(name),
            _ => None,
        }
    }

    /// An uninitialized untyped `$` scalar declaration (`my $x;`) seeds the
    /// Any type object, not Nil (PLAN 8.5 step 3). The substitution happens
    /// only at RHS-emission time: the AST keeps the synthesized
    /// `Literal(Nil)` so every default-init recognition site (redeclaration
    /// no-op, shadow-slot capture, block-inline, do-expr value) still
    /// matches. `$/`/`$!` stay Nil per S02-types/nil.t; `is default(...)`
    /// decls keep the Nil seed so the trailing ApplyVarTrait replaces it
    /// with the default; `:=` binds and explicit `= Nil` initializers keep
    /// their own paths.
    pub(super) fn uninit_untyped_scalar_defaults_to_any(
        name: &str,
        expr: &Expr,
        type_constraint: Option<&str>,
        custom_traits: &[(String, Option<Expr>)],
        bind: Option<crate::ast::bind_decl::BindKind>,
        has_initializer: bool,
    ) -> bool {
        !name.starts_with('@')
            && !name.starts_with('%')
            && !name.starts_with('&')
            && name != "/"
            && name != "!"
            && name != "$/"
            && name != "$!"
            && type_constraint.is_none()
            && matches!(expr, Expr::Literal(lit) if lit.is_nil())
            && !has_initializer
            && bind != Some(crate::ast::bind_decl::BindKind::Scalar)
            && !custom_traits.iter().any(|(t, _)| t == "default")
    }

    /// Return the zero value for a native type alias whose declaration was
    /// parsed before the alias could be resolved. Ordinary native types are
    /// lowered by the parser; aliases need the same value supplied here so an
    /// uninitialized `my time $x` (`constant time = int64`) does not attempt to
    /// store the synthesized Nil into a native slot.
    pub(super) fn native_default_expr_for_constraint(&self, constraint: &str) -> Option<Expr> {
        let resolved = self.resolve_type_alias_constraint(constraint);
        let (base, _) = crate::value::missing_param::strip_type_smiley(&resolved);
        // A self-alias marks a user subset shadowing the native spelling.
        let shadowed = |t: &HashMap<String, String>| t.get(base).is_some_and(|v| v == base);
        if shadowed(&self.type_aliases) || shadowed(&self.outer_type_aliases) {
            None
        } else if crate::native_types::is_native_int_type(base) {
            Some(Expr::Literal(crate::ast::Literal::int(0)))
        } else if matches!(base, "num" | "num32" | "num64") {
            Some(Expr::Literal(crate::ast::Literal::num(0.0)))
        } else if base == "str" {
            Some(Expr::Literal(crate::ast::Literal::str(String::new())))
        } else {
            None
        }
    }

    /// The `Any` type-object literal seeded by
    /// `uninit_untyped_scalar_defaults_to_any` sites.
    pub(super) fn any_type_object_expr() -> Expr {
        Expr::Literal(crate::ast::Literal::package(crate::symbol::wk::any()))
    }

    /// Whether a mutating method on a subscript still takes the name-based
    /// `IndexElemAutoviv` path (`$!attr{k}.push(1)`, `$*dyn<k>.push(1)`): a
    /// scalar the subscript chain cannot box into a cell by name. Every other
    /// root hands the method a location (`IndexInvocantRef { vivify }`, ADR-13823),
    /// and `pop`/`shift`/`splice` never vivify, so they are plain method calls.
    // Cost: O(d), d = subscript depth of the chain.
    // TODO: vivify attribute, dynamic and package scalars through their binding
    // too, then retire the name-based path.
    pub(super) fn is_mutating_method_on_index(
        &self,
        target: &Expr,
        method_name: &crate::symbol::Symbol,
    ) -> bool {
        let method = method_name.resolve();
        if !crate::compile_shared::vivifies_undefined_receiver(method.as_str())
            || matches!(method.as_str(), "ASSIGN-KEY" | "BIND-KEY" | "ASSIGN-POS")
        {
            return false;
        }
        let Expr::Index {
            target: idx_target, ..
        } = target
        else {
            return false;
        };
        // Chains deeper than one level have their own entry.
        if matches!(idx_target.as_ref(), Expr::Index { .. }) {
            return false;
        }
        !self.vivifying_chain_root_supported(idx_target)
            && self.postfix_index_name(idx_target).is_some()
    }

    /// [`Self::is_mutating_method_on_index`] for a *nested* subscript target
    /// (`$!attr<a><b>.push(..)`).
    // Cost: O(d), d = subscript depth of the chain.
    pub(super) fn is_nested_mutating_method_on_index(
        &self,
        target: &Expr,
        method_name: &crate::symbol::Symbol,
    ) -> bool {
        let method = method_name.resolve();
        if !crate::compile_shared::vivifies_undefined_receiver(method.as_str())
            || matches!(method.as_str(), "ASSIGN-KEY" | "BIND-KEY" | "ASSIGN-POS")
        {
            return false;
        }
        let Expr::Index {
            target: idx_target, ..
        } = target
        else {
            return false;
        };
        matches!(idx_target.as_ref(), Expr::Index { .. })
            && !self.vivifying_chain_root_supported(idx_target)
    }

    /// Extract the variable name from a DoStmt(VarDecl { .. }) expression,
    /// used for `++state $` patterns. A `constant` declares no variable to step.
    pub(super) fn extract_vardecl_name(expr: &Expr) -> Option<String> {
        if let Expr::DoStmt(stmt) = expr
            && let Stmt::VarDecl {
                name,
                constant: None,
                ..
            } = stmt.as_ref()
        {
            Some(name.clone())
        } else {
            None
        }
    }

    /// Build an assignment expression that writes `value` into the lvalue
    /// `target`. Used to desugar a ternary (or other selector) on the LHS of an
    /// assignment, e.g. `(cond ?? $a !! $b) = v` becomes a ternary whose
    /// branches are `$a = v` and `$b = v`. Returns `None` when `target` is not a
    /// supported lvalue shape.
    // ast-walkers: allow -- a lowering: builds the assignment for each branch of an lvalue
    pub(super) fn assign_expr_for_lvalue(target: &Expr, value: &Expr) -> Option<Expr> {
        match target {
            Expr::Var(name) => Some(Expr::AssignExpr {
                name: name.clone(),
                expr: Box::new(value.clone()),
                is_bind: false,
            }),
            Expr::ArrayVar(name) => Some(Expr::AssignExpr {
                name: format!("@{}", name),
                expr: Box::new(value.clone()),
                is_bind: false,
            }),
            Expr::HashVar(name) => Some(Expr::AssignExpr {
                name: format!("%{}", name),
                expr: Box::new(value.clone()),
                is_bind: false,
            }),
            Expr::Index {
                target,
                index,
                is_positional,
                ..
            } => Some(Expr::IndexAssign {
                target: target.clone(),
                index: index.clone(),
                value: Box::new(value.clone()),
                is_positional: *is_positional,
                spelling: Default::default(),
            }),
            Expr::Grouped(inner) => Self::assign_expr_for_lvalue(inner, value),
            // Nested selector on a branch, e.g. `cond1 ?? (cond2 ?? $a !! $b) !! $c`.
            Expr::Ternary {
                cond,
                then_expr,
                else_expr,
            } => {
                let branch = |target: &Expr| {
                    Box::new(
                        Self::assign_expr_for_lvalue(target, value)
                            .unwrap_or_else(|| Self::refused_assign(target, value)),
                    )
                };
                Some(Expr::Ternary {
                    cond: cond.clone(),
                    then_expr: branch(then_expr),
                    else_expr: branch(else_expr),
                })
            }
            // `(cond ?? l(1) !! $c.a) = rhs`: what an `is rw` routine or
            // method returned is assigned through.
            Expr::Call { name, args, .. } | Expr::UserRoutineCall { name, args, .. } => Some(
                crate::lvalue_call::assign_named_sub(name.resolve(), args.clone(), value.clone()),
            ),
            Expr::MethodCall {
                target,
                name,
                args,
                modifier: None,
                quoted: false,
                sugar: false,
            } => Some(crate::lvalue_call::assign_method(
                (**target).clone(),
                Expr::Literal(crate::ast::Literal::str(name.resolve())),
                args.clone(),
                value.clone(),
                crate::lvalue_call::AssignMethodHints {
                    target_var: match target.as_ref() {
                        Expr::Var(variable) => Some(variable.clone()),
                        _ => None,
                    },
                    ..Default::default()
                },
            )),
            _ => None,
        }
    }

    /// Like `assign_expr_for_lvalue` but never fails: a non-lvalue branch target
    /// (e.g. the literal `9` in `cond ?? 9 !! $x`) becomes an expression that
    /// raises the read-only error when evaluated -- which only happens if that
    /// branch is the one selected, matching raku's runtime "Cannot modify an
    /// immutable value". Used to desugar a ternary lvalue on the LHS of `=` where
    /// one branch may not be assignable.
    pub(super) fn ternary_branch_assign(target: &Expr, value: &Expr) -> Expr {
        Self::assign_expr_for_lvalue(target, value)
            .unwrap_or_else(|| Self::refused_assign(target, value))
    }

    /// The assignment of `value` to `target`, which is not assignable: both are
    /// evaluated, then the read-only error is raised.
    // Cost: O(n), n = size of both expressions.
    fn refused_assign(target: &Expr, value: &Expr) -> Expr {
        if let Expr::Literal(lit) = target.peel_parens()
            && matches!(lit.view(), crate::ast::LitView::Nil)
        {
            return Expr::AssignExpr {
                name: "Nil".to_string(),
                expr: Box::new(value.clone()),
                is_bind: false,
            };
        }
        Expr::desugar_block(vec![
            Stmt::Expr(target.clone()),
            Stmt::Expr(value.clone()),
            Stmt::Expr(Expr::Call {
                name: crate::symbol::Symbol::intern("__mutsu_assignment_ro"),
                args: Vec::new(),
                listop: false,
            }),
        ])
    }

    /// Peel the source-preserving compound-assignment marker (`$x += 1`,
    /// `$x .= meth`) off an expression, yielding the assignment expansion the
    /// compiler actually runs. The marker is transparent to execution, so every
    /// analysis that asks "is this an assignment, and to what?" must see through
    /// it. Nested markers (a chained `.=`) are peeled to the innermost one.
    // ast-walkers: allow -- a spine: peels nested compound-assignment markers
    pub(super) fn peel_compound_assign(expr: &Expr) -> &Expr {
        match expr {
            Expr::CompoundAssign { expanded, .. } => Self::peel_compound_assign(expanded),
            other => other,
        }
    }

    /// The scalar/aggregate lvalue name an assignment-shaped expression writes
    /// to, seeing through a compound-assignment marker.
    pub(super) fn assign_expr_lvalue_name(expr: &Expr) -> Option<&str> {
        match Self::peel_compound_assign(expr) {
            Expr::AssignExpr { name, .. } => Some(name.as_str()),
            _ => None,
        }
    }

    /// The variable a subscript lvalue (`@a[0]++`, `%h<k>:delete`, `x[0]++`)
    /// writes through. Its callers emit a named opcode without evaluating the
    /// target expression, so it accepts a root with a side effect
    /// (`ASSIGN`/`DECL`) only where the caller checks
    /// [`Compiler::index_assign_target_requires_eval`], and never peels
    /// `temp (...)` (whose evaluation is the save) or parentheses (which would
    /// expose a `(my @a = ...)` declaration the caller would then skip).
    /// A bareword root counts only when it names a variable here (`my \x`,
    /// a sigil-less `constant`): `Hash<z>:delete` subscripts a type object.
    // Cost: O(w + |name|), w = wrappers peeled.
    pub(super) fn postfix_index_name(&self, target: &Expr) -> Option<String> {
        self.postfix_index_name_any(target)
            // `self` is the frame record's, not a named variable (ADR-14843):
            // the subscript works on the invocant expression.
            .filter(|name| name != "self")
    }

    fn postfix_index_name_any(&self, target: &Expr) -> Option<String> {
        let peel = LvaluePeel::ASSIGN | LvaluePeel::DECL | LvaluePeel::SIGILLESS;
        match target.lvalue_root(peel)? {
            crate::ast::LvalueRoot::Key(key) => Some(key),
            crate::ast::LvalueRoot::Sigilless(name)
                if self.names_term_constant(name) || self.bareword_denotes_variable(name) =>
            {
                Some(self.sigilless_storage_key(name))
            }
            crate::ast::LvalueRoot::Sigilless(_) => None,
        }
    }

    /// [`Compiler::postfix_index_name`] for an op that writes the container by
    /// that name: `%OUTER::h<k>++` past an inner `%h` names the outer
    /// container's own key (see [`Compiler::outer_write_target`]).
    // Cost: O(w + |name| + s), w = wrappers peeled, s = scopes in the chain.
    pub(super) fn written_container_name(&mut self, target: &Expr) -> Option<String> {
        let name = self.postfix_index_name(target)?;
        if !name.contains("OUTER::") && !name.contains("OUTERS::") {
            return Some(name);
        }
        let written = self.outer_write_target(&name, false);
        Some(written.filter(|key| key != "Nil").unwrap_or(name))
    }

    /// The variable an element assignment (`@a[0] = 1`, `x<k> = 1`) writes
    /// through: [`Compiler::postfix_index_name`]'s roots, plus `temp (...)`,
    /// and any bareword -- one this unit cannot see (an `EVAL`'d `x[0] = 1`
    /// over an outer `my \x`) is still resolved by name at run time.
    // Cost: O(w + |name|), w = wrappers peeled.
    pub(super) fn index_assign_target_name(&self, target: &Expr) -> Option<String> {
        // `@OUTER::a[0] = v` names a binding of an enclosing scope, which no
        // by-name store reaches past a shadow: assign into the container the
        // lexical `OUTER::` read yields instead (it is reference-shared), like
        // `$r[0] = v` on a `$r` holding an Array (#10857).
        if matches!(target, Expr::ArrayVar(n) | Expr::HashVar(n) if n.starts_with("OUTER::")) {
            return None;
        }
        self.assign_root_key(
            target,
            LvaluePeel::ASSIGN
                | LvaluePeel::DECL
                | LvaluePeel::SIGILLESS
                // (temp %hash){key} = value → treat as %hash{key} = value
                // TODO: implement proper temp save/restore semantics
                | LvaluePeel::TEMP,
        )
    }

    pub(super) fn index_assign_target_requires_eval(target: &Expr) -> bool {
        matches!(
            Self::peel_compound_assign(target),
            Expr::AssignExpr { .. } | Expr::DoStmt(_)
        )
    }

    /// Extract the variable name from a method call target (e.g., `$foo.bar` → "foo").
    pub(super) fn method_call_target_var_name(target: &Expr) -> Option<String> {
        match target {
            Expr::Var(name) => Some(name.clone()),
            Expr::BareWord(_) => Some(String::new()),
            _ => None,
        }
    }

    /// Detect `@arr.map(-> $v is rw {$v})` pattern where the map closure is an
    /// identity function with an `is rw` parameter. Returns the array variable
    /// name (e.g. "@n") so the caller can compile a direct array slice assignment.
    pub(super) fn map_rw_identity_target_name(&self, target: &Expr) -> Option<String> {
        if let Expr::MethodCall {
            target: method_target,
            name: method_name,
            args: method_args,
            ..
        } = target
            && method_name.as_str() == "map"
            && method_args.len() == 1
            && let Expr::AnonSubParams {
                params,
                param_defs,
                body,
                ..
            } = &method_args[0]
            && params.len() == 1
            && param_defs.len() == 1
            && param_defs[0].traits.iter().any(|t| t == "rw")
        {
            // Check if the body is an identity function: just returns the parameter.
            let final_expr = crate::ast::last_value_stmt(body, crate::ast::TailSkip::Markers);
            if let Some(Stmt::Expr(Expr::Var(var_name))) = final_expr
                && *var_name == params[0]
            {
                return self.index_assign_target_name(method_target);
            }
        }
        None
    }

    /// Returns (var_name, inner_index_expr, inner_positional) for a nested
    /// index target like `$x[outer][inner]` / `%h<outer>[inner]` etc.
    /// `inner_positional` is the `is_positional` flag of the inner Index node
    /// (the one closer to the variable), e.g. for `%h<key>[42]` it is false
    /// (because `<key>` is associative).
    pub(super) fn index_assign_nested_target<'a>(
        &self,
        target: &'a Expr,
    ) -> Option<(String, &'a Expr, bool)> {
        if let Expr::Index {
            target: inner_target,
            index: inner_index,
            is_positional: inner_is_positional,
            ..
        } = target
            && let Some(name) = self.index_assign_target_name(inner_target)
        {
            return Some((name, inner_index, *inner_is_positional));
        }
        None
    }

    /// Extract a chain of indices from arbitrarily deep nested Index nodes.
    /// For `@a[0][1][2]` the target of IndexAssign is `Index{target: Index{target: ArrayVar("a"), [0]}, [1]}`.
    /// This returns `(var_name, vec![(index_expr, is_positional), ...])` from innermost to outermost.
    /// The outermost index (from IndexAssign itself) is NOT included -- caller adds it.
    // Cost: O(d + w), d = subscript depth, w = wrappers peeled at the root.
    pub(super) fn index_assign_deep_nested_target<'a>(
        &self,
        target: &'a Expr,
    ) -> Option<(String, Vec<(&'a Expr, bool)>)> {
        let mut chain = Vec::new();
        let root = target.index_path(&mut chain);
        if chain.len() < 2 {
            // Single level is handled by index_assign_nested_target
            return None;
        }
        Some((self.index_assign_target_name(root)?, chain))
    }

    /// Like `index_assign_deep_nested_target`, but accepts a chain of any depth
    /// (one or more) and does not reserve the outermost subscript for the
    /// caller. Used by the multi-dim assignment, whose own dimensions are a
    /// separate subscript group: `%o<inner>{1;2}` is the chain `[<inner>]` over
    /// the root `%o` plus the `{1;2}` dimension group.
    ///
    /// Returns `(var_name, vec![(index_expr, is_positional), ...])` ordered from
    /// innermost (closest to the variable) to outermost.
    // Cost: O(d + w), d = subscript depth, w = wrappers peeled at the root.
    pub(super) fn index_chain_target<'a>(
        &self,
        target: &'a Expr,
    ) -> Option<(String, Vec<(&'a Expr, bool)>)> {
        let mut chain = Vec::new();
        let root = target.index_path(&mut chain);
        if chain.is_empty() {
            return None;
        }
        Some((self.index_assign_target_name(root)?, chain))
    }

    /// Register `our`-scoped subs declared inside *nested* blocks early, so
    /// they are reachable via the `OUR::` pseudo-package before (or regardless
    /// of whether) the declaring block has executed. Raku installs `our sub`s
    /// into the package at compile time, so `&OUR::foo()` resolves even when
    /// called from an enclosing or sibling scope before the block that
    /// textually contains the declaration has run.
    ///
    /// Only plain `Block`/`SyntheticBlock` nesting is traversed: an `our sub`
    /// inside a routine/class body closes over that body's frame, so hoisting
    /// it to the unit level would be wrong. Direct (depth-0) children are left
    /// to `hoist_sub_decls`, which already registers them.
    pub(super) fn hoist_nested_our_subs(&mut self, stmts: &[Stmt]) {
        let nested = super::body_scans::nested_our_subs(stmts);
        for decl in nested {
            // The hoisted copy is retagged below; the source-order declaration
            // keeps its own traits.
            let mut hoisted = decl.clone();
            let name = match &mut hoisted {
                Stmt::SubDecl {
                    name,
                    custom_traits,
                    ..
                } => {
                    custom_traits.retain(|(t, _)| crate::ast::routine_trait::is_kept_ahead(t));
                    *name
                }
                _ => unreachable!("nested_our_subs() only collects SubDecl statements"),
            };
            // This IS a hoist-pass registration, so say so — exactly as
            // `hoist_sub_decls` does. Without it an `our multi` lifted out of
            // a nested block registered here, at the compunit head, long
            // before the block's own `our proto` had run, and the "Cannot
            // declare individual multi candidates in 'our' scope" check fired
            // on a perfectly valid
            // `{ our proto f(...) {*}; our multi f(...) {...} }`. The
            // in-sequence registration inside the block runs after the proto
            // and enforces the check for real.
            let idx = self.add_sub_decl_plan(
                &hoisted,
                crate::ast::DeclPass {
                    hoisted: true,
                    ..Default::default()
                },
            );
            self.code.emit(OpCode::RegisterDecl(idx));
            // Remember the hoisted plan so the source-order compile of the
            // same declaration hands it the bytecode it compiles, exactly
            // like `hoist_sub_decls` does (`Compiler::hoisted_sub_plans`) —
            // without this, this plan's `compiled_routine_keys` stays empty
            // forever (ADR-0019 C6e-3c: `CompiledSubDeclPlan` no longer has
            // an AST body to fall back to when that happens).
            if let Some(key) = Self::sub_decl_site_key(decl) {
                self.hoisted_sub_plans.push((name, key, idx, false));
            }
        }
    }

    /// Whether a statement list declares any routine (`sub`/`token`/`rule`/…)
    /// at its top level, or imports some (`use Test` registers `skip`, `ok`, ...
    /// for the block alone). Used to decide whether a for-loop or `do` body needs
    /// routine-registry scoping (hoist + snapshot/restore). Mirrors the set of
    /// statements that [`Self::hoist_sub_decls`] acts on (`Stmt::SubDecl`).
    pub fn stmts_declare_routines(stmts: &[Stmt]) -> bool {
        stmts.iter().any(|s| {
            matches!(
                s,
                Stmt::SubDecl { .. } | Stmt::ProtoDecl { .. } | Stmt::Use { .. }
            ) || is_lexical_rule_decl(s)
        })
    }

    /// Whether a statement list declares a lexical type (`my class`,
    /// `my role`, `my grammar`, `my enum`, `my subset`) at its top level: a body compiled as its own
    /// chunk must then run inside a block scope, whose exit takes the type's
    /// name out of scope again (#18178).
    // Cost: O(n), n = top-level statements.
    pub fn stmts_declare_lexical_types(stmts: &[Stmt]) -> bool {
        stmts.iter().any(|s| {
            matches!(
                s,
                Stmt::ClassDecl {
                    is_lexical: true,
                    ..
                } | Stmt::RoleDecl {
                    is_lexical: true,
                    ..
                } | Stmt::EnumDecl { is_my: true, .. }
                    | Stmt::SubsetDecl { is_my: true, .. }
                    | Stmt::Package { is_my: true, .. }
            )
        })
    }

    /// Whether `stmts` declare a named `sub` at their top level.
    // Cost: O(n), n = the statements.
    pub fn stmts_declare_named_routines(stmts: &[Stmt]) -> bool {
        stmts
            .iter()
            .any(|s| matches!(s, Stmt::SubDecl { name, .. } if !name.is_empty()))
    }

    /// Position of a top-level `unit module`/`unit package` declaration in
    /// `stmts`, plus the constant-pool index of its qualified name. Used to
    /// emit the runtime package switch ahead of the sub-hoist pass, and to
    /// tell the statements that precede the declaration (which are *not* in
    /// the package) from the ones that follow it; see the call site in
    /// `compile_unit()`.
    pub(super) fn unit_package_split(&mut self, stmts: &[Stmt]) -> Option<(usize, u32)> {
        // `unit module M is export;` parses to a header wrapper around the
        // declaration, so look through it.
        let (pos, name) = stmts.iter().enumerate().find_map(|(i, s)| {
            match crate::ast::package_header::declaration(s) {
                Some(Stmt::Package {
                    name,
                    is_unit: true,
                    ..
                }) => Some((i, name.resolve())),
                _ => None,
            }
        })?;
        let qualified = self.qualify_package_name(&name);
        Some((pos, self.code.add_constant(Value::str(qualified))))
    }

    /// Hoist sub declarations: emit RegisterDecl(Sub) for all SubDecl statements
    /// before executing the rest of the block, so that `&name` references
    /// are available before the sub declaration appears in source order.
    /// Note: we only emit RegisterDecl here, not compile_sub_body, because
    /// the normal SubDecl handling will compile the body. Compiling here
    /// would cause the compiled_functions map (which is flat) to be overwritten
    /// by later hoists from other scopes.
    pub(super) fn seed_user_listop_shadows(&mut self, stmts: &[Stmt]) {
        for stmt in stmts {
            let name = match stmt {
                Stmt::SubDecl { name, .. } | Stmt::ProtoDecl { name, .. } => name.resolve(),
                _ => continue,
            };
            if matches!(
                name.as_str(),
                "push"
                    | "pop"
                    | "shift"
                    | "unshift"
                    | "append"
                    | "prepend"
                    | "splice"
                    | "die"
                    | "return"
            ) {
                self.user_listop_shadows.insert(name);
            }
        }
    }

    /// Mark this compiler as compiling a routine/closure BODY, and record which
    /// routine names that body redeclares within itself. See
    /// [`Compiler::lexical_dup_routines`].
    pub(super) fn mark_lexical_body(&mut self, body: &[Stmt]) {
        self.in_lexical_scope = true;
        // Per name: (protos, singles, multis) declared directly in this body.
        // One `proto` plus any number of `multi`s is ONE routine, not a
        // redeclaration; a second `proto`, a second single, or a single mixed
        // with either really is one (raku raises X::Redeclaration for all three).
        let mut tally: HashMap<String, (usize, usize, usize)> = HashMap::new();
        for stmt in body {
            let (name, is_proto, is_multi) = match stmt {
                Stmt::ProtoDecl { name, .. } => (name.resolve(), true, false),
                Stmt::SubDecl { name, multi, .. } => (name.resolve(), false, *multi),
                _ => continue,
            };
            let (protos, singles, multis) = tally.entry(name.clone()).or_default();
            if is_proto {
                *protos += 1;
            } else if is_multi {
                *multis += 1;
            } else {
                *singles += 1;
            }
            if *protos > 1 || *singles > 1 || (*singles == 1 && *protos + *multis > 0) {
                self.lexical_dup_routines.insert(name);
            }
        }
    }

    pub(super) fn hoist_sub_decls(&mut self, stmts: &[Stmt], lexical_hoist: bool) {
        self.note_routine_answers(stmts);
        if lexical_hoist {
            self.begin_block_lexical_routines(stmts);
            self.note_lexsubs_of_escaping_subs(stmts);
            // The scope's own `constant T = Type` aliases, which its hoisted
            // routines' signatures see (#21605); the scope's exit restores
            // the enclosing table (`pop_dynamic_scope_lexical`).
            for (name, target) in super::body_scans::type_aliases(stmts) {
                self.type_aliases.insert(name, target);
            }
        }
        self.seed_user_listop_shadows(stmts);
        // Every scope entry that hoists its routines also declares the
        // placeholders of its statically named `require`s (see
        // `require_stubs`): both are compile-time declarations of the scope.
        self.hoist_require_stubs(stmts);
        self.note_predeclared_vars(stmts);
        self.share_later_decls(stmts);
        // A `proto` first: registering it clears its family (#20907).
        self.hoist_protos(stmts, lexical_hoist);
        if self.unit_subs_prehoisted && !lexical_hoist {
            return;
        }
        self.hoist_subs_in_order(stmts, lexical_hoist);
    }

    /// Note, at a scope's entry, every variable its statement list declares:
    /// the scope's pad holds them from its entry (#10511). Each scope-entry
    /// hoist (`hoist_sub_decls`, `hoist_typed_var_decls`) calls it; the notes
    /// are a set, so a scope reached by both is noted once.
    // Cost: O(s), s = statements in `stmts`.
    pub(super) fn note_predeclared_vars(&mut self, stmts: &[Stmt]) {
        // A `for` body parks its own frame in `pending_scope_frame` while its
        // routines are hoisted: the innermost `local_scopes` entry is then the
        // ENCLOSING scope, which must not learn the body's declarations (#13531).
        let scope = self.local_scopes.len() - 1;
        let mut sigilless = SigillessPredecls::default();
        sigilless.visit_stmts(stmts);
        for name in sigilless.names {
            match self.pending_scope_frame.as_mut() {
                Some(frame) => frame.note_future_sigilless(name),
                None => {
                    std::rc::Rc::make_mut(&mut self.local_scopes[scope]).note_future_sigilless(name)
                }
            }
        }
        // What follows a `unit module` is that package's.
        let outer = (self.current_package.clone(), self.in_unit_package);
        for stmt in stmts {
            if let Some(Stmt::Package {
                name,
                is_unit: true,
                ..
            }) = crate::ast::package_header::declaration(stmt)
            {
                self.current_package = self.qualify_package_name(name.as_str());
                self.in_unit_package = true;
            }
            for (name, registered) in self.scope_types_ahead(stmt) {
                match self.pending_scope_frame.as_mut() {
                    Some(frame) => frame.note_type_ahead(&name, registered),
                    None => std::rc::Rc::make_mut(&mut self.local_scopes[scope])
                        .note_type_ahead(&name, registered),
                }
            }
            if let Some(decl) = crate::ast::package_header::declaration(stmt) {
                for term in super::written_packages::package_constants(decl) {
                    let frame = match self.pending_scope_frame.as_mut() {
                        Some(frame) => frame,
                        None => std::rc::Rc::make_mut(&mut self.local_scopes[scope]),
                    };
                    frame.note_package_constant(term);
                }
            }
            // A package is no type, but hides one of a scope around it.
            if let Some(Stmt::Package {
                name,
                is_unit: false,
                is_my,
                decl_id,
                body,
                ..
            }) = crate::ast::package_header::declaration(stmt)
                && !crate::qualified::is_qualified(*name)
                // A stub names what its definition does.
                && !Self::is_stub_class_body(body)
            {
                // The export machinery finds `EXPORT` by its plain name.
                let plain = name.with_str(|name| matches!(name, "EXPORT" | "EXPORTHOW"));
                let storage = (*is_my && *decl_id != 0 && !plain).then(|| {
                    let qualified = self.qualify_package_name(name.as_str());
                    format!("{qualified}\u{0}{decl_id}")
                });
                let full = (!*is_my && !self.current_package.contains("::&"))
                    .then(|| self.declared_type_name(name.as_str(), false));
                let frame = match self.pending_scope_frame.as_mut() {
                    Some(frame) => frame,
                    None => std::rc::Rc::make_mut(&mut self.local_scopes[scope]),
                };
                if !frame.names_type(name.as_str()) {
                    frame.note_type_ahead(name.as_str(), None);
                    if let Some(storage) = storage {
                        frame.note_lexical_package(name.as_str(), storage);
                    }
                    if let Some(full) = full {
                        frame.note_open_package(name.as_str(), full);
                    }
                }
            }
            if let Stmt::EnumDecl { name, variants, .. } = stmt {
                let frame = match self.pending_scope_frame.as_mut() {
                    Some(frame) => frame,
                    None => std::rc::Rc::make_mut(&mut self.local_scopes[scope]),
                };
                for (key, _) in variants {
                    // The key of an anonymous enum hides one further out.
                    let full = match name.as_str() {
                        "" => key.clone(),
                        name => format!("{name}::{key}"),
                    };
                    frame.note_enum_key(key, full);
                }
            }
            // A term `\v` under its own key: it declares no `$v`.
            if let Stmt::VarDecl {
                is_our,
                type_constraint,
                constant,
                ..
            } = stmt
                && let Some(name) = crate::term_names::stmt_decl_storage_name(stmt)
            {
                let frame = match self.pending_scope_frame.as_mut() {
                    Some(frame) => frame,
                    None => std::rc::Rc::make_mut(&mut self.local_scopes[scope]),
                };
                frame.note_predeclared(&name, *is_our);
                if constant.is_some() {
                    frame.note_constant(&name);
                }
                if let Some(ty) = type_constraint {
                    frame.note_predeclared_type(&name, ty);
                }
            }
        }
        (self.current_package, self.in_unit_package) = outer;
    }

    /// The variables of a block in a package body that an `EVAL` here means:
    /// those that no scope of this code hides.
    // Cost: O(n * s), n = the names of such blocks, s = open scopes.
    pub(super) fn block_names_for_eval(&self) -> Vec<String> {
        self.body_block_names
            .iter()
            .chain(self.hoisted_from_names.iter())
            .filter(|name| !self.local_scopes.iter().any(|frame| frame.declares(name)))
            .cloned()
            .collect()
    }

    /// The names that an `EVAL` in `code`, a routine body declared here, or in
    /// a closure of it can mean around the routine: not those that a scope of
    /// the routine around the call declares.
    // Cost: O(e * n log s), e = those calls, n = the names each can use, s =
    // the names a scope declares; O(1) without any.
    pub(super) fn evalled_around(&self, code: &CompiledCode) -> Vec<Symbol> {
        if !code.static_name_lookup {
            return Vec::new();
        }
        let around = self.full_scope_chain().len();
        let of_routine = |scope: &crate::opcode::EvalScope, name: &String| {
            scope.scopes.iter().skip(around).any(|frame| {
                let at = frame.names.binary_search_by(|(known, _)| known.cmp(name));
                at.is_ok()
            })
        };
        code.eval_reachable_scopes()
            .flat_map(|scope| {
                let names = scope.names.iter();
                names.filter(move |name| !of_routine(scope, name))
            })
            .map(|name| Symbol::intern(name))
            .collect()
    }

    /// `hoisted_from_names` for code nested in this one.
    // Cost: O(n * s), n = those names, s = open scopes; O(1) without any.
    pub(super) fn evalled_names_of_hoisting_blocks(&self) -> std::rc::Rc<[String]> {
        let names = &self.hoisted_from_names;
        let hidden = |name: &String| self.local_scopes.iter().any(|frame| frame.declares(name));
        if !names.iter().any(hidden) {
            return std::rc::Rc::clone(names);
        }
        names.iter().filter(|name| !hidden(name)).cloned().collect()
    }

    /// Record, for this chunk's `EVAL` undeclared-variable check, every
    /// lexical the static scopes around this call site declare -- including
    /// those declared later in the source (`CompiledCode::eval_scopes`).
    /// Returns the scope's index, for [`Self::mark_eval_site`].
    // Cost: O(n log n + s * n), n = names declared in the enclosing scope
    // chain, s = scopes noted before.
    pub(super) fn note_eval_scope_names(&mut self) -> u32 {
        let mut names: Vec<String> = self
            .enclosing_scopes
            .iter()
            .chain(self.declaring_scopes.iter())
            .chain(self.local_scopes.iter())
            .flat_map(|frame| frame.all_declared_names())
            // A statement of a package body is compiled apart from the scopes
            // around it, whose lexicals are listed here.
            .chain(self.package_body_lexicals.iter())
            // The code of an `EVAL` sees what the scopes around that declare.
            .chain(self.outside_eval_names.iter())
            .chain(self.hoisted_from_names.iter())
            .cloned()
            // In an `EVAL`'d unit, a `\x` of the code that called it.
            .chain(
                self.enclosing_sigilless
                    .iter()
                    .map(|name| crate::term_names::term_key(name)),
            )
            .collect();
        names.sort_unstable();
        names.dedup();
        let type_terms = names
            .iter()
            .filter_map(|name| crate::term_names::term_spelling(name))
            .filter(|term| self.bareword_names_type(&Expr::BareWord(term.to_string())))
            .map(str::to_string)
            .collect();
        let routines = self.lexsubs_for_eval_site();
        // A `sub` of the package hides a `&name` of a scope around the package:
        // the unit needs the binding as well.
        let hiding: Vec<Symbol> = names
            .iter()
            .filter_map(|name| name.strip_prefix('&'))
            .filter(|name| {
                !self.local_map.contains_key(format!("&{name}").as_str())
                    && self.hides_package_variable(name)
            })
            .map(Symbol::intern)
            .chain(self.eval_caller_vars.recompiled_routines.iter().copied())
            .filter(|name| !routines.contains(name))
            .collect();
        let site = crate::opcode::EvalScope {
            type_terms,
            types_over_terms: self.words_of_types_over_terms(),
            constants_over_terms: self.constants_over_terms(),
            own_native_names: self.own_native_named_types(),
            code_vars: self.code_vars_called_by_name(&names),
            names,
            routines: routines.iter().chain(&hiding).copied().collect(),
            scopes: self.outside_scopes_here(),
            import_chain: self.lexical_import_chain.iter().rev().copied().collect(),
            hidden_imports: self.hidden_imports_here(),
            packages: self.packages_here(),
        };
        self.capture_hidden_names();
        for name in &site.names {
            self.share_code_variable(name);
        }
        // The unit can name any of them, so this body captures them all.
        for &name in &routines {
            self.note_lexsub_code_var(name.as_str());
        }
        let scopes = &mut self.code.eval_scopes;
        let scope = scopes
            .iter()
            .position(|known| *known == site)
            .unwrap_or_else(|| {
                scopes.push(site);
                scopes.len() - 1
            });
        // The routine-declared ones shadow a same-named class/package `my` in
        // the `EVAL`'d unit (#21673).
        let mut seen: std::collections::HashSet<crate::symbol::Symbol> = self
            .code
            .eval_routine_scoped_names
            .iter()
            .copied()
            .collect();
        // Sorted: the names come out of hash sets, and the list is part of
        // the precompiled unit, which must be byte-identical across compiles.
        // So do those of a block in the package's body. An `our` is in the
        // store itself; a constant is its scope's all the same.
        let mut fresh: Vec<&String> = self
            .routine_scoped_names_here()
            .chain(&self.body_block_names)
            .chain(self.hoisted_from_names.iter())
            .filter(|name| !self.nearest_is_our(name) || self.names_constant(name))
            .collect();
        fresh.sort_unstable();
        let fresh: Vec<crate::symbol::Symbol> = fresh
            .into_iter()
            .map(|name| crate::symbol::Symbol::intern(name))
            .filter(|sym| seen.insert(*sym))
            .collect();
        let around = |sym: &crate::symbol::Symbol| {
            let name = sym.as_str();
            self.routine_scoped_names.contains(name)
                || self.body_block_names.contains(name)
                || self.hoisted_from_names.iter().any(|known| known == name)
        };
        let own: Vec<_> = fresh.iter().filter(|sym| !around(sym)).copied().collect();
        self.code.eval_own_names.extend(own);
        self.code.eval_routine_scoped_names.extend(fresh);
        // Of a block in the package's body, those that nothing in this code
        // hides at the site.
        let of_block = self.block_names_for_eval();
        self.evalled_block_names.extend(of_block);
        self.note_eval_site_chain();
        scope as u32
    }

    /// Have the code variable `name` (`my &f`) declared with a shared cell:
    /// the code of an `EVAL` here may keep it, or assign to it later. Nothing
    /// for another variable, which gets its cell when that code is made, and
    /// for a routine.
    // Cost: O(s) for a code variable, s = scope frames; else O(1).
    pub(super) fn share_code_variable(&mut self, name: &str) {
        if !name.starts_with('&') {
            return;
        }
        let Some(&slot) = self.local_map.get(name) else {
            self.register_container_ref_capture_if_free(name);
            return;
        };
        if Self::is_plain_lexical_name(&name[1..])
            && !self.code_name_is_routine(name)
            && !self.code.needs_cell_ref_capture_slots.contains(&slot)
        {
            self.code.needs_cell_ref_capture_slots.push(slot);
        }
    }

    /// Put [`OpCode::EvalSite`] right before the call just emitted, which
    /// runs in `scope`: the arguments are evaluated by then, so nothing else
    /// runs in between. A call that compiled to another shape gets none, and
    /// the run-time check then accepts the names of every scope of the chunk.
    ///
    /// A call gets one site. An expression that compiles by way of another
    /// form of itself (`('a' ~ 'b').EVAL`) comes here once per form.
    // Cost: O(1).
    pub(super) fn mark_eval_site(&mut self, scope: u32) {
        let Some(at) = self.code.ops.len().checked_sub(1) else {
            return;
        };
        if at > 0 && matches!(self.code.ops[at - 1], OpCode::EvalSite(_)) {
            return;
        }
        if matches!(
            self.code.ops[at],
            OpCode::CallFunc { .. }
                | OpCode::CallFuncNamed { .. }
                | OpCode::CallMethod { .. }
                | OpCode::CallMethodMut { .. }
        ) {
            let line = self.code.op_lines[at];
            self.code.ops.insert(at, OpCode::EvalSite(scope));
            self.code.op_lines.insert(at, line);
        }
    }

    /// Put [`OpCode::EvalSite`] before the look-up of a name known at run time
    /// only (`::($n)`, `&::($n)`) that the caller emits next, when a routine
    /// of a block around it can be meant: as in an `EVAL`, it is nearer than a
    /// `my &name` further out. Or a `my &name` of the package's body, which a
    /// sub does not find in its env.
    // Cost: as `lexsubs_for_eval_site`, plus O(p), p = the lexicals around
    // code of a package, and as `note_eval_scope_names` when there is either.
    pub(super) fn emit_code_name_site(&mut self) {
        let code_variable = || {
            !crate::qualified::is_global_package(crate::symbol::Symbol::intern(
                &self.current_package,
            )) && self
                .full_scope_chain()
                .iter()
                .flat_map(|frame| frame.all_declared_names())
                .chain(self.package_body_lexicals.iter())
                .any(|name| name.starts_with('&'))
        };
        if code_variable() || !self.lexsubs_for_eval_site().is_empty() {
            let scope = self.note_eval_scope_names();
            self.code.emit(OpCode::EvalSite(scope));
        }
    }

    /// [`Self::note_eval_scope_names`] for the method spellings of an `EVAL`
    /// (`$code.EVAL`, `$code.AST`).
    // Cost: O(1), or as `note_eval_scope_names` for such a call.
    pub(super) fn note_method_eval(&mut self, expr: &Expr) -> Option<u32> {
        if let Expr::MethodCall { name, .. } = expr
            && name.with_str(crate::opcode::compiles_in_caller_scope)
        {
            return Some(self.note_eval_scope_names());
        }
        None
    }

    /// Record the import sets lexically around a site that resolves a name
    /// at run time (an `EVAL` call, a `::(...)` / `&::(...)` lookup): what it
    /// starts inside, instead of the sets of whatever blocks are open when it
    /// runs (ADR-8751).
    // Cost: O(s), s = sets in the enclosing import chain.
    pub(super) fn note_eval_site_chain(&mut self) {
        let chain: Vec<Symbol> = self.lexical_import_chain.iter().rev().copied().collect();
        if !self.code.eval_site_chains.contains(&chain) {
            self.code.eval_site_chains.push(chain);
        }
        self.note_site_hidden_imports(None);
    }

    /// Emit the hoist-pass registration of one `Stmt::SubDecl`: a plan-only
    /// `RegisterDecl` whose bodies (and the slot bakes that need the
    /// declaration's own textual position) are handed over by the
    /// source-order compile of the same declaration (`hoisted_sub_plans`).
    pub(super) fn hoist_one_sub_decl(&mut self, stmt: &Stmt, lexical_hoist: bool) {
        let mut hoisted = stmt.clone();
        if let Stmt::SubDecl { custom_traits, .. } = &mut hoisted {
            // Strip user-defined custom traits during hoisting.
            // Traits like `is description(...)` require types/roles to be
            // registered first; they will be applied during the normal pass.
            // Keep internal (__) and well-known traits (default, DEPRECATED).
            custom_traits.retain(|(t, _)| crate::ast::routine_trait::is_kept_ahead(t));
        }
        // Every hoist-pass registration (including the mainline hoist, which
        // passes `lexical_hoist == false`) is marked so the `our multi` scope
        // check can skip this early pass and instead validate at in-sequence
        // registration, where an `our proto` declared later in the same scope
        // is already registered.
        let pass = crate::ast::DeclPass {
            hoisted: true,
            lexical_hoist,
            nested_scope: self.decl_scope_depth > 0,
            ..Default::default()
        };
        let idx = self.add_sub_decl_plan(&hoisted, pass);
        self.code.emit(OpCode::RegisterDecl(idx));
        // A hoisted routine is in its scope's pad from the scope's
        // entry, so a `MY::` read before the declaration lists it.
        if let Stmt::SubDecl {
            name,
            name_expr: None,
            multi,
            ..
        } = stmt
        {
            self.note_scope_sub(*name, *multi);
        }
        // Remember the hoisted plan so the source-order compile of the
        // same declaration can hand it the bytecode it compiles (see
        // `Compiler::hoisted_sub_plans`).
        if let Stmt::SubDecl { name, .. } = stmt
            && let Some(key) = Self::sub_decl_site_key(stmt)
        {
            self.hoisted_sub_plans.push((*name, key, idx, true));
        }
    }

    /// The key pairing a declaration's hoist-pass plan with its source-order
    /// compile (`hoisted_sub_plans`): the registration fingerprint of the
    /// declaration as written. The plans' own fingerprints hash the parameter
    /// types after `constant` type aliases are resolved, and the source order
    /// can resolve an alias the hoist pass had not seen yet (#21926). `None` for a declaration with a
    /// computed name, which has no fingerprint.
    // Cost: O(n), n = the declaration's signature and body size (one hash).
    pub(super) fn sub_decl_site_key(stmt: &Stmt) -> Option<u64> {
        let Stmt::SubDecl {
            name_expr: None,
            params,
            param_defs,
            body,
            return_type,
            multi,
            is_rw,
            is_raw,
            ..
        } = stmt
        else {
            return None;
        };
        Some(crate::ast::sub_registration_fingerprint_from(
            crate::ast::function_body_fingerprint(params, param_defs, body),
            return_type.as_ref(),
            *multi,
            *is_rw,
            *is_raw,
        ))
    }

    /// Hoist `my TYPE $var;` type constraints: emit `SetVarType` for every
    /// top-level plain `my` declaration with a type constraint before executing
    /// the rest of the block, so an earlier statement that reads/assigns the
    /// variable by name (e.g. `EVAL '$x = "abc"'` running before the textual
    /// `my Int $x;`) already sees its declared type. Mirrors Raku's block-scope
    /// declaration visibility: within a block, a `my` name and its type are
    /// known for the whole block, even though the value-initialization only
    /// runs when execution reaches that statement (roast
    /// S04-declarations/my-6e.t: "also a type error"). Only the type-constraint
    /// side table is pre-registered here, never the value, so re-running the
    /// real `VarDecl` later in sequence is an idempotent no-op for the type and
    /// still performs the actual (re-)initialization.
    pub(super) fn hoist_typed_var_decls(&mut self, stmts: &[Stmt]) {
        self.note_predeclared_vars(stmts);
        self.share_later_decls(stmts);
        self.hoist_pending_dynamic_decls(stmts);
        self.plan_lexical_type_shells(stmts);
        // Pre-register each declaration with the constraint its own compile
        // will persist, `use variables :D/:U`'s implicit smiley included: the
        // pragma statements of this block are tracked in order, then the
        // pragma in effect at block entry is put back for the real compile.
        let pragma_at_entry = self.variables_pragma;
        // While every statement so far is inert (see `stmt_is_inert_prefix`),
        // nothing has run between block entry and the declaration at hand, so
        // the declaration's own `SetVarType*` — emitted before its initializer
        // — registers the constraint before anything could observe the name,
        // and a hoisted copy would only register it a second time on every
        // execution (#11467: a loop body's leading `my Str $c = "a"` paid for
        // two registrations per iteration). A phaser anywhere in the block can
        // run code at entry (`ENTER`, `FIRST`, `PRE`), so it turns this off;
        // so does a `use variables` pragma in effect, whose implicit smiley
        // the hoist (and only the hoist) derives here.
        let mut prefix_inert =
            pragma_at_entry.is_none() && !stmts.iter().any(|s| matches!(s, Stmt::Phaser { .. }));
        for stmt in stmts {
            if stmt.is_marker() {
                continue;
            }
            let hoist_redundant = prefix_inert && Self::decl_registers_before_init(stmt);
            prefix_inert = prefix_inert && Self::stmt_is_inert_prefix(stmt);
            if let Stmt::Use { module, arg, .. } = stmt
                && module == "variables"
            {
                self.apply_variables_pragma_stmt(arg.as_ref());
                continue;
            }
            if hoist_redundant {
                continue;
            }
            // `state TYPE $x` hoists exactly like `my TYPE $x`: Raku's
            // block-start declaration visibility does not distinguish the two.
            // It is safe on `state` because `SetVarTypeHoisted` is
            // value-neutral (see its opcode doc) — it registers the constraint
            // and seeds ONLY a name nothing has bound, so a `state` container
            // that survives from a previous entry is never reset.
            //
            // `our TYPE $x` is not hoisted: a package variable's constraint is
            // registered when its declaration runs and is then carried by the
            // package variable's own cell (`OpCode::DeclareOurScalar`), so it
            // holds whichever name the variable is reached through.
            if let Stmt::VarDecl {
                name,
                type_constraint,
                is_our: false,
                is_state,
                is_dynamic,
                bind,
                custom_traits,
                marks,
                constant,
                ..
            } = stmt
                && !marks.begin_static_definite
                // Its type says nothing about the variable it names again.
                && marks.redeclares == crate::ast::var_marks::Redeclares::No
                && !custom_traits.iter().any(|(n, _)| n == "default")
            {
                let pragma_tc = self.variables_pragma_constraint(
                    name,
                    false,
                    type_constraint.as_deref(),
                    *constant,
                );
                let Some(tc) = pragma_tc.as_ref().or(type_constraint.as_ref()) else {
                    continue;
                };
                // `my Mu $x := ...` declares no constraint at all (see
                // `mu_constraint_is_unobservable_bind`), so there is none to
                // register ahead of it either.
                if pragma_tc.is_none()
                    && self.mu_constraint_is_unobservable_bind(
                        tc,
                        name,
                        *bind,
                        marks,
                        *is_state || *is_dynamic || constant.is_some(),
                    )
                {
                    continue;
                }
                let name_idx = self.code.add_constant(Value::str(name.clone()));
                let tc_idx =
                    self.code
                        .add_constant(Value::str(crate::type_smiley::name_empty_coercions(
                            tc.clone(),
                        )));
                self.emit_hoisted_set_var_type(name, name_idx, tc_idx, false);
            }
        }
        self.variables_pragma = pragma_at_entry;
    }

    /// Whether `stmt` is a plain `my` declaration whose compiled form registers
    /// its type constraint before it runs any code of its own, so a block-entry
    /// hoist of it is redundant when nothing executes before it (see
    /// `hoist_typed_var_decls`). `state` is excluded: its registration is not
    /// re-run on every entry the way a `my` declaration's is.
    fn decl_registers_before_init(stmt: &Stmt) -> bool {
        matches!(
            stmt,
            Stmt::VarDecl {
                is_state: false,
                is_our: false,
                where_constraint: None,
                custom_traits,
                constant: None,
                bind: None,
                marks,
                ..
            } if custom_traits.is_empty() && marks.is_plain()
        )
    }

    /// Whether executing `stmt` can run no code beyond its own declaration
    /// bookkeeping: a plain `my` declaration (see
    /// [`Self::decl_registers_before_init`]) whose initializer, if any, is a
    /// literal.
    pub(super) fn stmt_is_inert_prefix(stmt: &Stmt) -> bool {
        Self::decl_registers_before_init(stmt)
            && matches!(
                stmt,
                Stmt::VarDecl {
                    expr: Expr::Literal(_) | Expr::Host(_),
                    ..
                }
            )
    }

    /// Check if a class body is a stub (contains only `...`, `!!!`, or `???`).
    pub fn is_stub_class_body(body: &[Stmt]) -> bool {
        crate::ast::stub::is_stub_package_body(body)
    }

    /// Reorder statements so that when a stub class is followed later by its
    /// real definition, the real definition is moved right after the stub.
    /// This emulates Raku's compile-time class registration: by the time
    /// runtime code executes, stub classes have been filled in.
    ///
    /// Only applies to non-lexical ClassDecl statements, and only when there
    /// are no intervening class/role declarations between the stub and the
    /// real definition (to preserve inter-class dependency ordering).
    pub(super) fn reorder_stub_class_decls(stmts: &[Stmt]) -> Option<Vec<Stmt>> {
        // Collect names of stubbed classes and the index of the real definition.
        let mut stub_names = std::collections::HashMap::<String, usize>::new();
        let mut real_defs = std::collections::HashMap::<String, usize>::new();
        for (i, stmt) in stmts.iter().enumerate() {
            if let Stmt::ClassDecl {
                name,
                is_lexical,
                body,
                ..
            } = stmt
            {
                if *is_lexical {
                    continue;
                }
                let n = name.resolve();
                if Self::is_stub_class_body(body) {
                    stub_names.entry(n).or_insert(i);
                } else {
                    real_defs.insert(n, i);
                }
            }
        }
        // Find names that have both a stub and a later real definition,
        // with no intervening class/role declarations between them.
        let mut needs_move: Vec<(String, usize, usize)> = Vec::new();
        for (name, stub_idx) in &stub_names {
            if let Some(&real_idx) = real_defs.get(name) {
                if real_idx <= *stub_idx + 1 {
                    continue; // Already adjacent
                }
                // Check for intervening class/role declarations that could
                // have inter-dependencies with the stub class.
                // A versioned/authored declaration (`grammar G:ver<0.5.0>`)
                // arrives wrapped in a `SyntheticBlock` with its
                // `__MUTSU_SET_META__` call; it intervenes just the same
                // (CSS::Grammar: `grammar CSS::Grammar::Core {...}`, then
                // `grammar CSS::Grammar:ver<0.5.0>`, then `grammar
                // CSS::Grammar::Core is CSS::Grammar` -- moving the last one
                // up made its parent unknown).
                let is_type_decl =
                    |s: &Stmt| matches!(s, Stmt::ClassDecl { .. } | Stmt::RoleDecl { .. });
                let has_intervening_decls = stmts[stub_idx + 1..real_idx]
                    .iter()
                    .any(|s| crate::ast::package_header::declaration(s).is_some_and(is_type_decl));
                if !has_intervening_decls {
                    needs_move.push((name.clone(), *stub_idx, real_idx));
                }
            }
        }
        if needs_move.is_empty() {
            return None;
        }
        // Build reordered statement list: for each stub, insert the real
        // definition immediately after it, and skip the real def at its
        // original position.
        let moved_indices: std::collections::HashSet<usize> = needs_move
            .iter()
            .map(|(_, _, real_idx)| *real_idx)
            .collect();
        let stub_to_real: std::collections::HashMap<usize, usize> = needs_move
            .iter()
            .map(|(_, stub_idx, real_idx)| (*stub_idx, *real_idx))
            .collect();
        let mut result = Vec::with_capacity(stmts.len());
        for (i, stmt) in stmts.iter().enumerate() {
            if moved_indices.contains(&i) {
                // Skip — this real definition was moved after its stub.
                continue;
            }
            result.push(stmt.clone());
            if let Some(&real_idx) = stub_to_real.get(&i) {
                // Insert the real definition right after the stub.
                result.push(stmts[real_idx].clone());
            }
        }
        Some(result)
    }

    /// Pre-register declaration-only "shells" of class/role declarations, so a
    /// mainline statement that runs before the textual declaration can already
    /// construct the type. Emulates Raku's compile-time (BEGIN) type
    /// composition: the type (attributes, methods, composed roles) exists
    /// before any mainline statement runs, while procedural statements in the
    /// class body still execute at their textual position (`say "A"; class C {
    /// say "B" }` prints A then B). Real-world driver: Cro::HTTP::Router's
    /// `our $link-plugin = router-plugin-register('link')` at the top of the
    /// module body constructs `class PluginKey`, declared further down.
    ///
    /// Like `hoist_sub_decls`, this only *emits registrations* at the head of
    /// the scope; the original declarations still compile in place and
    /// re-register the full class (rebuilding the `ClassDef` from scratch, so
    /// nothing is duplicated). The shell body keeps only side-effect-free
    /// declaration statements (`has`/`method`/`does`/`trusts`), so no user
    /// code runs early. User custom traits are stripped, mirroring
    /// `hoist_sub_decls`. The hoisted pass makes the VM swallow shell
    /// registration errors (e.g. a parent type not yet available): a failed
    /// shell just means no pre-registration, and the in-place registration
    /// reports any real error.
    ///
    /// `unit` classes, runtime-named
    /// (`class ::($name)`) classes, and stub (`class C { ... }`) declarations
    /// are not shelled. A declaration preceded only by other declarations (the
    /// common file layout) is not shelled either: no user code can run before
    /// it registers in place, so a shell would be pure double-registration
    /// overhead. A lexical (`my`) class is shelled only in a scope with an
    /// `ENTER` phaser, whose plain declarations (`my C $c`) move to the head.
    pub(super) fn hoist_type_decl_shells(&mut self, stmts: &[Stmt]) {
        let original_package = self.current_package.clone();
        let original_in_unit_package = self.in_unit_package;
        let mut seen_runtime_stmt = false;
        let shells_lexical = Self::has_enter_phaser(stmts);
        for stmt in stmts {
            if let Some(Stmt::Package {
                name,
                is_unit: true,
                ..
            }) = crate::ast::package_header::declaration(stmt)
            {
                // Shells are emitted before source-order statements, but a
                // preceding unit declarator changes their lexical package.
                // Keep the compiler's qualification context in source order;
                // compile_unit already emits SetCurrentPackage before shells.
                self.current_package = self.qualify_package_name(name.as_str());
                self.in_unit_package = true;
            }
            if !seen_runtime_stmt {
                seen_runtime_stmt = !Self::runs_no_user_code(stmt);
                continue;
            }
            match stmt {
                Stmt::ClassDecl {
                    is_lexical,
                    is_unit: false,
                    name_expr: None,
                    body,
                    ..
                } if (!is_lexical || shells_lexical) && !Self::is_stub_class_body(body) => {
                    self.emit_type_decl_shell(stmt, TypeShell::Forward)
                }
                Stmt::RoleDecl { .. } => self.emit_type_decl_shell(stmt, TypeShell::Forward),
                _ => {}
            }
        }
        self.current_package = original_package;
        self.in_unit_package = original_in_unit_package;
    }

    /// Whether the scope `stmts` has an `ENTER` phaser of its own.
    // Cost: O(s), s = statements of the scope.
    pub(super) fn has_enter_phaser(stmts: &[Stmt]) -> bool {
        stmts.iter().any(|s| {
            matches!(
                s,
                Stmt::Phaser {
                    kind: PhaserKind::Enter,
                    ..
                }
            )
        })
    }

    /// The declarations of the types a scope with an `ENTER` phaser declares:
    /// its plain declarations, which may be typed by them, and its phasers run
    /// ahead of its other statements.
    // Cost: O(s), s = statements of the scope.
    fn enter_scope_types(stmts: &[Stmt]) -> impl Iterator<Item = &Stmt> {
        stmts.iter().filter(|stmt| match stmt {
            Stmt::ClassDecl {
                name_expr: None,
                body,
                ..
            } => !Self::is_stub_class_body(body),
            Stmt::RoleDecl { .. } => true,
            _ => false,
        })
    }

    /// Registers the shells of [`Self::enter_scope_types`].
    // Cost: O(n), n = size of the scope's type declarations.
    pub(super) fn emit_enter_type_shells(&mut self, stmts: &[Stmt]) {
        for stmt in Self::enter_scope_types(stmts) {
            self.emit_type_decl_shell(stmt, TypeShell::Forward);
        }
    }

    /// [`Self::emit_enter_type_shells`] as a statement, for a loop body that
    /// is lowered before it is compiled.
    // Cost: as `emit_enter_type_shells`.
    pub(super) fn enter_type_shells(stmts: &[Stmt]) -> Option<Stmt> {
        let shells: Vec<_> = Self::enter_scope_types(stmts)
            .map(|decl| crate::ast::NestedTypeShell {
                homes: Vec::new(),
                ours: Vec::new(),
                body_types: Vec::new(),
                packages: Vec::new(),
                decl: decl.clone(),
            })
            .collect();
        (!shells.is_empty()).then_some(Stmt::NestedTypeShells(shells))
    }

    /// The last `use`/`need`/`import` among a unit's leading statements (the
    /// ones before the first statement that runs user code), after which the
    /// unit's type shells register (see `Compiler::deferred_type_shells`).
    // Cost: O(s), s = leading statements.
    pub(super) fn leading_import_anchor(stmts: &[Stmt]) -> Option<&Stmt> {
        stmts
            .iter()
            .take_while(|stmt| Self::runs_no_user_code(stmt))
            .filter(|stmt| {
                matches!(
                    stmt,
                    Stmt::Use { .. } | Stmt::Need { .. } | Stmt::Import { .. }
                )
            })
            .last()
    }

    /// Whether a unit-level statement only declares or imports: it registers
    /// symbols but runs no user code, so nothing can forward-reference a
    /// later type while it runs.
    // Cost: O(1).
    pub fn runs_no_user_code(stmt: &Stmt) -> bool {
        // A `unit module`/`unit package` declarator only names the unit's
        // package; without user traits it runs nothing. Counting it as code
        // made every type after it in a module "forward-referenceable",
        // shelled ahead of the module's own `use`s (#18092).
        // The declarator may come wrapped with its adverbs (`unit module
        // X:ver<0.1>;`, `package_header`).
        if let Some(Stmt::Package {
            is_unit: true,
            custom_traits,
            ..
        }) = crate::ast::package_header::declaration(stmt)
        {
            return custom_traits.is_empty();
        }
        // The static half the BEGIN prologue splits off a declaration
        // (`my $o;` of `my $o = 42`) only creates its container. Counting it
        // as code shelled a role-composing class that followed it in the
        // prologue ahead of the earlier declarations, so the role body ran
        // there out of order and then again in place (#20001).
        if let Stmt::VarDecl { marks, .. } = stmt
            && (marks.static_half || marks.static_bind_half)
        {
            return true;
        }
        // The end of the BEGIN prologue and the point where the closures
        // `$*CU.add-check-code` queued run are code only when the parse queued
        // some: a check closure may name a type declared later, which then
        // needs its forward shell. With nothing queued they run nothing, and
        // counting them shelled every type after a unit's `use`s, so a
        // role-composing class ran its role body twice (#21526). A `BEGIN`
        // block in the prologue is a statement of its own and still counts.
        if matches!(stmt, Stmt::BeginPrologueEnd | Stmt::RunCheckCode) {
            return !crate::unit_source_text::has_queued_check_code();
        }
        matches!(
            stmt,
            Stmt::SetLine(..)
                | Stmt::MainlineStart
                | Stmt::Trace { .. }
                | Stmt::LanguageVersion { .. }
                | Stmt::Use { .. }
                | Stmt::No { .. }
                | Stmt::Need { .. }
                | Stmt::Import { .. }
                | Stmt::SubDecl { .. }
                | Stmt::ProtoDecl { .. }
                | Stmt::TokenDecl { .. }
                | Stmt::ClassDecl { .. }
                | Stmt::RoleDecl { .. }
                | Stmt::EnumDecl { .. }
                | Stmt::SubsetDecl { .. }
        )
    }

    /// Emit the hoisted declaration-only shell registration of one
    /// class/role declaration, qualified against the compiler's current
    /// package (see [`Self::hoist_type_decl_shells`]). A class keeps only the
    /// declaration subset of its body; a role keeps its whole body, whose
    /// statements only run when the role is composed.
    pub(super) fn emit_type_decl_shell(&mut self, stmt: &Stmt, kind: TypeShell) {
        let nested = kind != TypeShell::Forward;
        let keep_trait = crate::ast::routine_trait::is_kept_ahead;
        let pass = crate::ast::DeclPass {
            hoisted: true,
            hoisted_nested: nested,
            at_entry: kind == TypeShell::Entry,
            ..Default::default()
        };
        let mut shell = self.qualify_decl_name(stmt);
        let (decl_id, idx) = match &mut shell {
            Stmt::ClassDecl {
                name,
                name_expr,
                body,
                does_parents,
                custom_traits,
                decl_id,
                ..
            } => {
                let decl_id = *decl_id;
                // The methods see an `our \x` that the shell leaves out.
                let package = name_expr.is_none().then(|| {
                    self.declared_type_name(name.as_str(), self.decl_name_is_prequalified())
                });
                let saved_constants = self.enter_type_body_constants(body, package.as_deref());
                let body_names = crate::opcode::ClassBodyNames::of_class(body, does_parents);
                *body = Self::type_decl_shell_body(body, kind);
                // A nested shell is the compile-time declaration: it applies
                // the user traits, once (#12708).
                if !nested {
                    custom_traits.retain(|(t, _)| keep_trait(t));
                }
                let idx = self.add_class_decl_plan(&shell, pass);
                self.type_body_constants = saved_constants;
                if let Some(plan) = self.code.class_decl_plans.last_mut() {
                    plan.body_names = body_names;
                }
                (decl_id, idx)
            }
            Stmt::RoleDecl {
                custom_traits,
                body,
                decl_id,
                ..
            } => {
                let decl_id = *decl_id;
                // As for a class, a nested shell is the compile-time
                // declaration and applies the role's user traits, once
                // (#22078); the in-place registration then skips them.
                if !nested {
                    custom_traits.retain(|(t, _)| keep_trait(t));
                }
                // The role's methods keep their bodies, but not their user
                // traits: a `method m is also<x>` trait runs once, at the
                // real declaration. Run from the shell too, it ran twice,
                // and a HOW role it mixed in (Method::Also's
                // `AliasableRoleHOW`, whose `specialize` mixes a `compose`
                // hook into the consuming class's HOW) reached the class
                // before its real declaration, which then took that hook as
                // pre-existing and never ran it.
                Self::strip_role_shell_method_traits(body, &keep_trait);
                (decl_id, self.add_role_decl_plan(&shell, pass))
            }
            _ => return,
        };
        self.hoisted_type_shells.push((decl_id, idx));
        match self.deferred_type_shells.as_mut() {
            Some(deferred) if !nested => deferred.push(idx),
            _ => {
                self.code.emit(OpCode::RegisterDecl(idx));
            }
        }
    }

    /// Drop the user traits of every method (`method`, `multi method`,
    /// `proto method`) in a role shell's body, keeping the internal ones
    /// `keep_trait` names; see [`Self::emit_type_decl_shell`]. Methods are
    /// declared directly in the role body, so only its statements are read.
    // Cost: O(s), s = statements in the role body.
    fn strip_role_shell_method_traits(body: &mut [Stmt], keep_trait: &dyn Fn(&str) -> bool) {
        for stmt in body {
            match stmt {
                Stmt::MethodDecl { custom_traits, .. } => {
                    custom_traits.retain(|(t, _)| keep_trait(t));
                }
                Stmt::ProtoDecl {
                    custom_traits,
                    trait_args,
                    ..
                } => {
                    custom_traits.retain(|t| keep_trait(t));
                    trait_args.retain(|(t, _)| keep_trait(t));
                }
                _ => {}
            }
        }
    }

    /// The declaration-only subset of a class body used by
    /// [`Self::hoist_type_decl_shells`]: attribute/method/composition declarations
    /// are kept (with user custom traits stripped so trait_mod subs don't run
    /// twice), every statement with runtime effect is dropped. Class-level
    /// (`our`/`my`-scoped) attributes with initializers are dropped too — their
    /// initializer is evaluated eagerly at registration and may depend on
    /// mainline state.
    // ast-walkers: allow -- a transform: keeps the declarations of a type body, top-level members only
    fn type_decl_shell_body(body: &[Stmt], kind: TypeShell) -> Vec<Stmt> {
        let mut shell = Vec::new();
        for s in body {
            match s {
                Stmt::SetLine(..) => shell.push(s.clone()),
                Stmt::HasDecl {
                    is_our,
                    is_my,
                    default,
                    ..
                } => {
                    if (*is_our || *is_my) && default.is_some() {
                        continue;
                    }
                    let mut d = s.clone();
                    // A nested shell is the compile-time declaration: it runs
                    // the attribute traits, once (#21944).
                    if kind == TypeShell::Forward
                        && let Stmt::HasDecl { unknown_traits, .. } = &mut d
                    {
                        unknown_traits.clear();
                    }
                    shell.push(d);
                }
                Stmt::MethodDecl { .. } => {
                    let mut d = s.clone();
                    if let Stmt::MethodDecl { custom_traits, .. } = &mut d {
                        custom_traits.retain(|(t, _)| crate::ast::routine_trait::is_kept_ahead(t));
                    }
                    shell.push(d);
                }
                // ProtoDecl / TokenDecl / SubDecl register (package-scoped)
                // routines with redeclaration checks; registering them from the
                // shell would make the in-place registration a spurious
                // redeclaration. Forward references only need the type shape
                // (attributes/methods), so they are dropped from the shell.
                Stmt::DoesDecl { .. } | Stmt::TrustsDecl { .. } => shell.push(s.clone()),
                // The rules of a grammar the scope uses ahead of its place.
                Stmt::TokenDecl { .. } | Stmt::RuleDecl { .. } if kind == TypeShell::Entry => {
                    shell.push(s.clone());
                }
                crate::ast::sequence!(inner) => {
                    // `has ($a, $b)` list form arrives as a SyntheticBlock of
                    // HasDecls; keep the declaration subset of it.
                    let inner_shell = Self::type_decl_shell_body(inner, kind);
                    if !inner_shell.is_empty() {
                        shell.push(Stmt::SyntheticBlock(inner_shell));
                    }
                }
                _ => {}
            }
        }
        shell
    }

    /// Hoist top-level `use Test` declarations to the front of the compilation
    /// unit. In Raku, `use` is a BEGIN-time (compile-time) declaration, so the
    /// Test functions (`plan`, `ok`, `is`, ...) become available throughout the
    /// file regardless of textual position. Some roast tests (e.g. the
    /// CollationTest files) call `plan` before the textual `use Test;`, which
    /// only works because of these BEGIN semantics.
    ///
    /// We hoist only the core `Test` module (which is built in and needs no
    /// search path), not `Test::Util` or other `Test::*` submodules: those may
    /// depend on a preceding `use lib ...;` that we must not reorder past.
    ///
    /// A `use Test` never moves above a `BEGIN` that precedes it. Both are
    /// BEGIN-time effects, which run in source order (ADR-0134), and a BEGIN
    /// may set up what the module reads while it loads
    /// (`BEGIN %*ENV<RAKU_TEST_DIE_ON_FAIL> = 1; use Test;`). So the hoist
    /// target is just after the last such BEGIN.
    /// Returns a reordered statement list, or None if no move is needed.
    pub(super) fn hoist_test_use_decls(stmts: &[Stmt]) -> Option<Vec<Stmt>> {
        let is_test_use = |s: &Stmt| matches!(s, Stmt::Use { module, .. } if module == "Test");
        let first_test = stmts.iter().position(is_test_use)?;
        let start = stmts[..first_test]
            .iter()
            .rposition(|s| {
                matches!(
                    s,
                    Stmt::Phaser {
                        kind: crate::ast::PhaserKind::Begin,
                        ..
                    }
                )
            })
            .map_or(0, |i| i + 1);
        // No move needed if the Test uses are already a contiguous run
        // starting at the hoist target.
        let already_prefix = stmts[start..]
            .iter()
            .enumerate()
            .filter(|(_, s)| is_test_use(s))
            .enumerate()
            .all(|(pos, (idx, _))| pos == idx);
        if already_prefix {
            return None;
        }
        let mut hoisted: Vec<Stmt> = stmts[..start].to_vec();
        let mut rest: Vec<Stmt> = Vec::new();
        for stmt in &stmts[start..] {
            if is_test_use(stmt) {
                hoisted.push(stmt.clone());
            } else {
                rest.push(stmt.clone());
            }
        }
        hoisted.extend(rest);
        Some(hoisted)
    }
}
