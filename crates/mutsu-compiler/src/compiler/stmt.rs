use super::block_imported_vars::ImportedVarSource;
use super::const_fold::scalar_constant_key;
use super::type_redeclaration::TypeDeclKind;
use super::*;
use crate::ast::var_marks::TermMark;
use crate::symbol::Symbol;
use crate::value::LiteralValueExt;
use crate::value::RegexLitValueExt;

mod default;
mod sink_bind;

impl Compiler {
    /// The statements of a `when` or `default` body, leaving the last one's
    /// value. `rw_branch`: the clause is the tail of an `is rw` routine.
    // Cost: O(n), n = AST nodes of the body.
    fn compile_clause_stmts(&mut self, body: &[Stmt], rw_branch: bool) {
        let Some((last, init)) = body.split_last() else {
            return;
        };
        for stmt in init {
            self.compile_stmt_discarding_value(stmt);
        }
        self.rw_tail_branch = rw_branch;
        if !self.compile_when_tail_stmt(last) {
            self.compile_stmt(last);
        }
        self.rw_tail_branch = false;
    }

    /// Pre-qualify a class/role declaration's name with the compiler's
    /// `current_package` when compiling inside a `unit module`/`unit class`/
    /// `unit role` body. Bare names (no `::`) are rewritten to
    /// `Pkg::Name`. Compound names are relative as well; only `GLOBAL::`
    /// names and top-level declarations stay unchanged.
    pub(super) fn qualify_decl_name(&self, stmt: &Stmt) -> Stmt {
        if !self.in_unit_package
            || self.current_package == "GLOBAL"
            || self.current_package.contains("::&")
        {
            return stmt.clone();
        }
        let bare = match stmt {
            Stmt::ClassDecl { name, .. } | Stmt::RoleDecl { name, .. } => name.resolve(),
            _ => return stmt.clone(),
        };
        if bare.starts_with("GLOBAL::") {
            return stmt.clone();
        }
        let qualified = format!("{}::{}", self.current_package, bare);
        let qualified_sym = Symbol::intern(&qualified);
        let pkg = self.current_package.clone();
        let qualify_parent = |p: &String| -> String {
            if p.contains("::") || p.is_empty() {
                return p.clone();
            }
            // Well-known builtin types should not be package-qualified.
            // "Grammar" inside a module should stay "Grammar", not become
            // "MyModule::Grammar".
            if crate::compile_shared::is_builtin_role_name(
                p.split_once('[').map(|(base, _)| base).unwrap_or(p),
            ) || crate::compile_shared::BUILTIN_PARENT_TYPES.contains(&p.as_str())
            {
                return p.clone();
            }
            // `my class S is K` beside a `my class K` of a block names that one,
            // bound under the bare name there, and not a `K` of the package.
            if self
                .written_param_type(p.split_once('[').map_or(p, |(base, _)| base))
                .is_some_and(|registered| registered.contains('\u{0}'))
            {
                return p.clone();
            }
            format!("{}::{}", pkg, p)
        };
        match stmt {
            Stmt::ClassDecl {
                name_expr,
                parents,
                class_is_rw,
                is_hidden,
                is_lexical,
                hidden_parents,
                does_parents,
                repr,
                body,
                language_version,
                custom_traits,
                is_unit,
                is_native,
                export_tags,
                marks,
                implicit_grammar_parent,
                is_grammar,
                decl_id,
                parent_args,
                body_parents,
                ..
            } => {
                let new_parents: Vec<String> = parents.iter().map(&qualify_parent).collect();
                let new_does: Vec<String> = does_parents.iter().map(&qualify_parent).collect();
                let new_hidden: Vec<String> = hidden_parents.iter().map(&qualify_parent).collect();
                // Re-key alongside `parents`/`does_parents`/`hidden_parents`
                // above so `parent_args` lookups by the (now qualified)
                // parent string still hit (ADR-0019 D4-1).
                let new_parent_args: Vec<(String, Vec<Expr>)> = parent_args
                    .iter()
                    .map(|(k, v)| (qualify_parent(k), v.clone()))
                    .collect();
                Stmt::ClassDecl {
                    spans: Default::default(),
                    name: qualified_sym,
                    name_expr: name_expr.clone(),
                    parents: new_parents.clone(),
                    class_is_rw: *class_is_rw,
                    is_hidden: *is_hidden,
                    is_lexical: *is_lexical,
                    hidden_parents: new_hidden,
                    does_parents: new_does,
                    repr: repr.clone(),
                    body: body.clone(),
                    language_version: language_version.clone(),
                    custom_traits: custom_traits.clone(),
                    is_unit: *is_unit,
                    is_native: *is_native,
                    export_tags: export_tags.clone(),
                    marks: crate::ast::PackageMarks {
                        source_compound_name: crate::qualified::is_qualified(Symbol::intern(&bare))
                            .then(|| bare.clone()),
                        // The qualified parent names above are a guess that the
                        // name is a type of this package. When it is a trait
                        // instead (`is foo`), it is dispatched under the name
                        // as written (#11349).
                        parent_spellings: parents
                            .iter()
                            .zip(&new_parents)
                            .filter(|(written, qualified)| written != qualified)
                            .map(|(written, qualified)| (qualified.clone(), written.clone()))
                            .collect(),
                        ..marks.clone()
                    },
                    implicit_grammar_parent: *implicit_grammar_parent,
                    is_grammar: *is_grammar,
                    decl_id: *decl_id,
                    parent_args: new_parent_args,
                    // Re-key alongside `parents` so the body-positioned marker
                    // still matches the qualified name it marks.
                    body_parents: body_parents.iter().map(&qualify_parent).collect(),
                }
            }
            Stmt::RoleDecl {
                type_params,
                type_param_defs,
                is_export,
                export_tags,
                body,
                is_rw,
                is_lexical,
                language_version,
                custom_traits,
                decl_id,
                marks,
                ..
            } => Stmt::RoleDecl {
                spans: Default::default(),
                name: qualified_sym,
                type_params: type_params.clone(),
                type_param_defs: type_param_defs.clone(),
                is_export: *is_export,
                export_tags: export_tags.clone(),
                body: body.clone(),
                is_rw: *is_rw,
                is_lexical: *is_lexical,
                language_version: language_version.clone(),
                custom_traits: custom_traits.clone(),
                decl_id: *decl_id,
                marks: crate::ast::PackageMarks {
                    source_compound_name: crate::qualified::is_qualified(Symbol::intern(&bare))
                        .then(|| bare.clone()),
                    ..marks.clone()
                },
            },
            _ => stmt.clone(),
        }
    }

    /// Returns true if the expression contains a state variable declaration at
    /// its OWN block level. Used to decide whether `StateVarInitGuard` can
    /// safely skip evaluation of a state variable's RHS initializer, and
    /// whether an inline nested block needs a `ResetStateLocals`.
    ///
    /// The walk (`body_scans::expr_declares_state`) descends through every
    /// expression but stops at anything that introduces a block of its own
    /// (`Block`, `Lambda`, `AnonSub`, `Gather`, `do {}`, ...): a `state` in
    /// there belongs to *that* clone and is reset at its entry, so descending
    /// would only make this block emit a redundant reset.
    ///
    /// Descending at all matters because a `state` declaration is usually not
    /// the whole expression: `++state $n` parses as a `Unary` around the decl,
    /// so a shallow test missed it and an `if` branch holding one never emitted
    /// its reset — `sub f { if 1 { ++state $n } }` counted 1, 2, 3 across calls
    /// where raku restarts at 1 each time.
    // Cost: O(n), n = size of the part of `expr` in the block's own scope.
    pub(super) fn expr_has_state_decl(expr: &Expr) -> bool {
        super::body_scans::expr_declares_state(expr)
    }

    /// Slice 2a/2b (`docs/scalar-array-sharing.md`): `$scalar = @arr` / `$scalar
    /// = %hash` (and the chained `$scalar = $other`) shares the source container
    /// by reference (raku semantics) rather than snapshotting it. The source
    /// variable name is known at compile time, so flag the upcoming
    /// `SetLocal`/`AssignExpr` with `MarkArrayShareSource` to promote both to a
    /// shared `ContainerRef` cell. For a scalar source the runtime only shares
    /// when it actually holds a container (a plain `$x = $y` stays a copy).
    /// `@`/`%`/`&` targets (copy/bind elsewhere) are skipped.
    fn try_emit_array_share(&mut self, name: &str, expr: &Expr) -> bool {
        if name.starts_with('@') || name.starts_with('%') || name.starts_with('&') {
            return false;
        }
        // A chained share (`$r = $q` where `$q` may hold a container) is
        // included: the runtime no-ops when `$q` is a plain scalar, so this
        // stays a copy.
        let Some(source) = expr.container_var_key() else {
            return false;
        };
        // A `with`'s once-evaluated temp lives in a raw local slot that only
        // its own `SetLocalRaw` writes (`compile_expr_do_stmt`). Promoting
        // it to a shared cell would park that cell in the env, where the next
        // `GetLocal` of the slot adopts it -- so a `with X -> \d` inside a loop
        // kept answering the first iteration's value (#18377). Nothing can
        // reassign the temp through the share, so there is nothing to share:
        // the target takes the value itself.
        if crate::with_desugar::is_tmp_name(&source) {
            return false;
        }
        // The temporary that holds what a call returned tells a container from
        // an Array by whether it holds a cell (`@$r &&= 7`).
        if crate::ast::call_result::is_call_result_name(&source) {
            return false;
        }
        // A slot-only loop parameter (#19625) is readonly and has no env
        // binding of its own name, so there is no source binding to promote:
        // the target takes the value, whose aggregate is the element's own.
        if self.is_readonly_loop_param_var(&Expr::Var(source.clone())) {
            return false;
        }
        self.with_escape(true, |c| c.compile_expr(expr));
        let name_idx = self.code.add_constant(Value::str(source));
        self.code.emit(OpCode::MarkArrayShareSource(name_idx));
        true
    }

    fn compile_assignment_rhs_for_target(&mut self, name: &str, expr: &Expr) {
        // A native value of another kind: a fresh value, nothing shared.
        if let Some(coerce) = self.native_store_coercion(name, expr) {
            self.compile_expr(expr);
            self.emit_native_coercion(coerce);
            return;
        }
        if self.try_emit_array_share(name, expr) {
            return;
        }
        // The RHS value is stored into the target, so a closure literal here
        // escapes the creating frame (escape analysis): force a shared cell for
        // the captured-and-mutated locals it closes over.
        //
        // A `$` variable assigned an Array slice (`my $s = @a[0..1]`) holds
        // the `List` of the selected elements' own containers, as rakudo's
        // slice is a `List` of the Array's Scalars: `$s.map({ $_ = 8 })` then
        // writes the Array (#17401). Only a subscript written as a list or a
        // range, never a single index, which stays a plain element read.
        let keeps_slice = !name.starts_with(['@', '%', '&', '\\']);
        let kept = keeps_slice
            .then(|| list_item_cells::answering_kept_slices(expr))
            .flatten();
        self.with_escape(true, |c| c.compile_expr(kept.as_ref().unwrap_or(expr)));
        if keeps_slice || name.starts_with('@') && list_item_cells::is_nested_slice(expr) {
            self.keep_slice_containers(expr);
        }
        self.emit_array_target_itemize(name, expr);
    }

    /// Emit the `ItemizeVar` an `@` target needs when its RHS is a `$` scalar
    /// VARIABLE, so the value is stored as one item rather than flattened.
    ///
    /// Split out of [`Self::compile_assignment_rhs_for_target`] so the
    /// EXPRESSION-position stores can emit it too: `(my @i = $c)` and
    /// `(@d = $c)` compile through `expr_block.rs`, which called `compile_expr`
    /// directly and so never itemized — the same assignment flattened only
    /// when written where its result is consumed.
    pub(super) fn emit_array_target_itemize(&mut self, name: &str, expr: &Expr) {
        // When assigning a `$` scalar variable to an `@` target, itemize
        // the value so it is treated as a single item (not flattened).
        // Sigilless variables (BareWord) are not itemized. A scalar bound
        // (`:=`) to a Positional is NOT a container, so use the var-aware
        // opcode which skips itemization for bound scalars.
        // A parenthesized single scalar (`@a = ($x)`) reaches here as
        // `Grouped(Var)` — unwrap it since `($x)` itemizes exactly like `$x`
        // (parens alone don't flatten; see roast S02-types/assigning-refs.t).
        let unwrapped = match expr {
            Expr::Grouped(inner) => inner.as_ref(),
            other => other,
        };
        // A `$=...` Pod document variable is bound, not a Scalar container, so
        // `my @a = $=pod` copies the blocks rather than nesting the document
        // in one element (see `scalar_var_is_item_container`).
        // A desugaring temp (`__with_tmp_N`, `__destructure_tmp__`, …) is not a
        // `$`-scalar container the source wrote — it is the slot a control
        // construct parked its once-evaluated value in. Itemizing it makes the
        // construct's own `@`/`%` binding see one element instead of the list:
        // `with (1,2,3) -> @m { @m.elems }` answered 1 against raku's 3, and
        // `with $str ~~ m:g/…/ -> @m` answered 1 against 2, which is what left
        // `Template::Nest::Fast` at 0/10. The lvalue spelling (`with $r -> @m`)
        // was already right because it routes through `given`'s alias bind, not
        // through this assignment path.
        if name.starts_with('@')
            && let Expr::Var(var_name) = unwrapped
            && !var_name.starts_with('=')
            && !Self::is_desugar_temp_name(var_name)
            && !self.is_bare_param(var_name)
        {
            let name_idx = self.variable_name_constant(var_name);
            let slot = self.local_map.get(var_name).copied();
            self.code.emit(OpCode::ItemizeVar { name_idx, slot });
        }
    }

    /// Whether `name` is one of mutsu's internal desugaring temps rather than a
    /// variable the source wrote. The same rule
    /// `rakuast::view::is_desugar_marker` uses, and for the same reason: an
    /// internal name has none of the container semantics a user variable has.
    pub(super) fn is_desugar_temp_name(name: &str) -> bool {
        name.starts_with("__")
    }

    pub(super) fn compile_condition_expr(&mut self, cond: &Expr) {
        match cond {
            Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Regex { .. }) => {
                self.compile_match_regex_topic(&lit.to_value(), false);
            }
            Expr::RegexLiteral { value, tree } | Expr::MatchRegexTree { value, tree } => {
                let value = value.to_value_with_tree(tree);
                self.compile_match_regex(&value);
            }
            other => self.compile_expr(other),
        }
    }

    fn extract_test_more_plan_arg(arg: &Option<Expr>) -> Option<&Expr> {
        let expr = arg.as_ref()?;
        if let Expr::Binary {
            left,
            op: TokenKind::FatArrow,
            right,
            ..
        } = expr
            && matches!(
                left.as_ref(),
                Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Str(key) if key == "tests")
            )
        {
            return Some(right.as_ref());
        }
        None
    }

    fn compile_test_more_use(&mut self, arg: &Option<Expr>) {
        // `Test::More` is provided by native Test functions.
        let test_name_idx = self.code.add_constant(Value::str_from("Test"));
        self.code.emit(OpCode::UseModule {
            name_idx: test_name_idx,
            tags_idx: None,
            arg_count: 0,
            lexical_set_idx: None,
            site: 0,
        });
        if let Some(plan_arg) = Self::extract_test_more_plan_arg(arg) {
            self.compile_expr(plan_arg);
            let plan_name_idx = self.code.add_constant(Value::str_from("plan"));
            self.code.emit(OpCode::CallFunc {
                name_idx: plan_name_idx,
                arity: 1,
                arg_sources_idx: None,
                literal_native_args: 0,
                static_arg_types: crate::opcode::StaticArgTypes::NONE,
            });
            self.code.emit(OpCode::SinkPop(false, true));
        }
    }

    /// Whether an `Index` expression's index is a syntactic shape that
    /// unambiguously produces a *slice* (several elements) rather than a
    /// single element: a `Range` (`1..3`, `1..^3`, ...), a comma list
    /// (`1, 3`), or bare `Whatever` (`*`). This is only a *fast path*: an
    /// index that is not one of these shapes may still hold a `Range` or a
    /// list at runtime (`my $r := 0..2; @a[$r]`), which
    /// `OpCode::ForElementSource` tells apart by the value read.
    pub(super) fn for_index_is_slice(index: &Expr) -> bool {
        // `@a[1..*-1]`: a range with a WhateverCode endpoint curries into a
        // WhateverCode that yields the range.
        let index = match index {
            Expr::WhateverCurry(inner, ..) => inner.as_ref(),
            other => other,
        };
        match index {
            Expr::Binary { op, .. } => matches!(
                op,
                crate::token_kind::TokenKind::DotDot
                    | crate::token_kind::TokenKind::DotDotCaret
                    | crate::token_kind::TokenKind::CaretDotDot
                    | crate::token_kind::TokenKind::CaretDotDotCaret
                    | crate::token_kind::TokenKind::DotDotDot
                    | crate::token_kind::TokenKind::DotDotDotCaret
            ),
            Expr::ArrayLiteral(_) | Expr::Whatever => true,
            _ => false,
        }
    }

    /// Whether a bare statement expression yields a syntactically fresh rvalue
    /// (a method call / `Foo.new`) whose value may invoke a user-defined `sink`
    /// method in sink context. Bare variables (`$x;`) and function-call returns
    /// (`frob();`) are excluded here: whether their value is a container
    /// depends on the callee, which `OpCode::SinkPopCall` asks at run time
    /// ([`Compiler::emit_sink_pop_call`], #11537).
    // ast-walkers: allow -- a spine: follows the statement that makes the value
    pub(super) fn stmt_value_may_user_sink(expr: &Expr) -> bool {
        match expr {
            Expr::MethodCall { .. } | Expr::DynamicMethodCall { .. } | Expr::CallOn { .. } => true,
            // A user-declared infix (`a |> b`) is a routine call whose result is
            // a fresh value, sunk like a method call's (Shell::DSL's pipeline
            // runs from its `sink` method).
            Expr::InfixFunc { .. } => true,
            // `$x but R` freshly composes a new mixin value, so it is an
            // rvalue by construction — never a container return the exclusion
            // above is guarding against. Raku sinks it as a statement.
            // `$x does R` as a statement is not sunk (measured on rakudo
            // 2026.09: it mixes into its target); the documented "increment on
            // sink, copy on assignment" idiom (`($b + 1) does role { method
            // sink { $b++ } }` as the body of a routine) runs through the
            // routine's result, which `SinkPopCall` sinks.
            Expr::Binary {
                left, op, right, ..
            } => super::sunk_tail::binary_value_may_user_sink(left, op, right),
            // `try EXPR`, `try { ... }` and `do { ... }` carry the value of
            // their last statement.
            Expr::Try { body, .. } | Expr::DoBlock { body, .. } => {
                crate::ast::last_value_stmt(body, crate::ast::TailSkip::Markers).is_some_and(
                    |stmt| matches!(stmt, Stmt::Expr(e) if Self::stmt_value_may_user_sink(e)),
                )
            }
            Expr::Grouped(inner) => Self::stmt_value_may_user_sink(inner),
            Expr::DoStmt(inner) => match inner.as_ref() {
                // `do { ... }` carries the value of its last statement.
                Stmt::Expr(e) => Self::stmt_value_may_user_sink(e),
                _ => false,
            },
            _ => false,
        }
    }

    /// Sink the value of a statement call to the routine `name`: its user
    /// `sink` runs when the callee hands back a decontainerized value
    /// (`OpCode::SinkPopCall`, #11537).
    pub(super) fn emit_sink_pop_call(&mut self, name: Symbol) {
        if self.stmt_unsunk {
            self.code.emit(OpCode::Pop);
            return;
        }
        let name_idx = self.code.add_constant(Value::str(name.resolve()));
        self.code.emit(OpCode::SinkPopCall(name_idx));
    }

    /// Sink the value of a statement that calls the code object `target`
    /// holds (`$c();`, `&c();`, `@c[0]();`). The constant names the variable
    /// with its sigil, or is a lone `$` for any other target.
    // Cost: O(1).
    pub(super) fn emit_sink_pop_call_on(&mut self, target: &Expr) {
        if self.stmt_unsunk {
            self.code.emit(OpCode::Pop);
            return;
        }
        let callee = match target {
            Expr::Var(name) => format!("${name}"),
            Expr::CodeVar(name) => format!("&{name}"),
            _ => "$".to_string(),
        };
        let name_idx = self.code.add_constant(Value::str(callee));
        self.code.emit(OpCode::SinkPopCall(name_idx));
    }

    /// Whether a bare statement expression is a pure container read — a bare
    /// variable mention (`$f;`, `@a;`, `%h;`) — rather than a freshly computed
    /// value. Raku's optimizer recognizes a bare variable mention as "Useless
    /// use of ... in sink context" (`parser::sink_warn::describe_useless`) and
    /// never actually forces/sinks it, so a stored unhandled `Failure` must
    /// not explode merely because the bare mention was reached: Raku decides
    /// a Failure's fate at *construction* time (throwing immediately there
    /// under `use fatal` — matched by the various `self.module.fatal_mode`
    /// assignment-time checks in the VM), not by re-examining it at every
    /// later mention. `my $f = "a".Int; { use fatal; $f; }` must not throw —
    /// `$f` was made without fatal, so it stays soft forever; the same is
    /// true even with no `use fatal` anywhere at all (`my $f = "a".Int; $f;`
    /// lives too).
    ///
    /// Deliberately narrower than `sink_warn::describe_useless` (which also
    /// covers literals and pure operators): those can never evaluate to a
    /// *stored* Failure, so only the bare-variable shapes matter here. A
    /// sigil-prefixed `Var` name is a synthetic bind-desugaring artifact (see
    /// `describe_useless`'s identical exclusion), not a user-written bare
    /// scalar — treated conservatively as forcing.
    // ast-walkers: allow -- a spine: follows the statement that makes the value
    pub(super) fn stmt_value_is_bare_container_read(expr: &Expr) -> bool {
        match expr {
            // A bare `X does R;` statement mixes into its target and leaves
            // it there: rakudo does not sink it, so a Failure target (now a
            // `Failure+{R}`) does not throw (`$f does R;`). The parenthesized
            // `(X does R);` is an ordinary expression statement and does.
            Expr::Binary { op, .. } => {
                matches!(op, crate::token_kind::TokenKind::Ident(name) if name == "does")
            }
            Expr::Grouped(inner) => {
                !matches!(inner.as_ref(), Expr::Binary { .. })
                    && Self::stmt_value_is_bare_container_read(inner)
            }
            Expr::Var(n) if n.starts_with(['$', '@', '%', '&']) => false,
            Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_) => true,
            _ => false,
        }
    }

    /// A native-typed pointy `if`/`with` (`if $c -> str $t { $seq := ... }`)
    /// lowers to a call of an anonymous block. When that block's tail is an
    /// assignment/bind, the call statement is that bind: its value is wanted
    /// by the bound variable, so the statement must not sink (consume) it.
    fn stmt_is_pointy_bind_call(expr: &Expr) -> bool {
        // The tail is a plain assignment/bind, also behind one trailing
        // statement modifier (`$seq := $seq.reverse if $r`).
        fn tail_binds_or_assigns(stmts: &[Stmt]) -> bool {
            fn tail(stmts: &[Stmt]) -> Option<&Stmt> {
                crate::ast::last_value_stmt(stmts, crate::ast::TailSkip::Markers)
            }
            let mut stmt = tail(stmts);
            if let Some(Stmt::If {
                then_branch,
                else_branch,
                is_statement_modifier: true,
                ..
            }) = stmt
                && else_branch.is_empty()
            {
                stmt = tail(then_branch);
            }
            match stmt {
                Some(Stmt::Assign { .. }) => true,
                Some(Stmt::Expr(e)) => Compiler::stmt_value_is_assignment(e),
                _ => false,
            }
        }
        matches!(
            expr,
            Expr::CallOn { target, .. }
                if matches!(target.as_ref(), Expr::AnonSubParams { body, .. } if tail_binds_or_assigns(body))
        )
    }

    /// Whether a statement-expression's value can only be the value of an
    /// element assignment — directly (`%h{$k} = ...;`) or behind an
    /// `if`/`unless` statement modifier. Deliberately does NOT descend into a
    /// `with`/`given` modifier: rakudo's topicalizing modifiers sink the
    /// assignment's value and DO throw a stored unhandled Failure
    /// (`%h{$k} = .UInt with "-1";` explodes in rakudo; the `if` form and the
    /// bare form do not — verified against raku 2026-08-09).
    // ast-walkers: allow -- a spine: follows the statement that makes the value
    pub(super) fn stmt_value_is_assignment(expr: &Expr) -> bool {
        // ast-walkers: allow -- a spine: follows the statement that makes the value
        fn tail_is_assignment(stmts: &[Stmt]) -> bool {
            crate::ast::last_value_stmt(stmts, crate::ast::TailSkip::Markers).is_some_and(|s| {
                match s {
                    Stmt::Expr(e) => Compiler::stmt_value_is_assignment(e),
                    _ => false,
                }
            })
        }
        match expr {
            Expr::IndexAssign { .. } | Expr::MultiDimIndexAssign { .. } => true,
            // `$obj.attr = ...` answers the attribute's container.
            Expr::LvalueCall { form, args } => matches!(
                crate::lvalue_call::classify(form.name(), args),
                Some(crate::lvalue_call::LvalueCall::AssignMethod(_))
            ),
            // `$x .= meth` and `$x //= v` are assignments too: the Failure
            // stored by `$x .= pred` or `$x &&= Failure.new` stays unthrown, as
            // for `$x = ...`.
            Expr::CompoundAssign { .. } => true,
            Expr::Grouped(inner) => {
                matches!(inner.as_ref(), Expr::CompoundAssign { .. })
            }
            Expr::DoStmt(inner) => match inner.as_ref() {
                Stmt::Expr(e) => Self::stmt_value_is_assignment(e),
                Stmt::If {
                    then_branch,
                    else_branch,
                    is_statement_modifier: true,
                    ..
                } => else_branch.is_empty() && tail_is_assignment(then_branch),
                _ => false,
            },
            _ => false,
        }
    }

    /// Whether `expr` is directly a list-assignment call
    /// (`__mutsu_assign_callable_lvalue(ArrayLiteral([...]), [], rhs)`, the
    /// parser's lowering of `($a, $b) = ...`) to existing variables — the same
    /// shape `expr_call.rs`'s list-assign branch matches. Used only to decide
    /// whether the statement's own synthetic result value (needed for a
    /// chained/nested assignment, useless when the statement itself sinks its
    /// value) can be skipped; see `Compiler::sunk_list_assign_result`.
    fn is_list_assign_call(expr: &Expr) -> bool {
        matches!(
            expr,
            Expr::LvalueCall { form, args }
                if matches!(
                    crate::lvalue_call::classify(form.name(), args),
                    Some(crate::lvalue_call::LvalueCall::AssignCallable(call))
                        if matches!(call.callable, Expr::ArrayLiteral(targets) if targets.iter().all(|t| {
                        matches!(
                            t,
                            Expr::Var(_)
                                | Expr::ArrayVar(_)
                                | Expr::HashVar(_)
                                | Expr::CodeVar(_)
                                | Expr::Whatever
                                | Expr::Index { .. }
                                | Expr::MultiDimIndex { .. }
                                | Expr::MethodCall { .. }
                                | Expr::DynamicMethodCall { .. }
                        ) || matches!(t, Expr::DoStmt(s) if matches!(s.as_ref(), Stmt::VarDecl { .. }))
                    }))
                )
        )
    }

    pub(super) fn is_start_call(expr: &Expr) -> bool {
        matches!(expr, Expr::Call { name, .. } if name.as_str() == "start")
    }

    pub(super) fn compile_stmt(&mut self, stmt: &Stmt) {
        if self.is_declared_ahead(stmt) {
            return;
        }
        // An exemption a statement records for its condition never outlives
        // it (a rewritten statement compiles a copy of the condition).
        let exempt_mark = self.fatalize_exempt.len();
        if self.fatalize_active() {
            self.note_fatalize_exempt_condition(stmt);
        }
        // A statement that opens a block takes what it contains out of the
        // routine's own block (#20539).
        let top = self.enter_inner_block_if(Self::opens_inner_block(stmt));
        let shadowed = self.publish_slots_stmt_shadows(stmt);
        let value_only = self.note_value_only(Self::value_only_operand(stmt));
        let copied_loop = Self::copied_loop(stmt).map_or(0, |body| body.as_ptr() as usize);
        let copied_loop = std::mem::replace(&mut self.copied_loop_body, copied_loop);
        let unsunk = std::mem::take(&mut self.unsunk_tail);
        let outer_unsunk = std::mem::replace(&mut self.stmt_unsunk, unsunk);
        let in_when_block = self.in_when_block;
        self.in_when_block &= !Self::catches_succeed(stmt);
        let first_own_slot = self.code.locals.len();
        self.compile_stmt_body(stmt);
        self.forget_rebound_slots(first_own_slot);
        self.in_when_block = in_when_block;
        self.stmt_unsunk = outer_unsunk;
        self.value_only_expr = value_only;
        self.copied_loop_body = copied_loop;
        if let Some(slots_idx) = shadowed {
            self.code.emit(OpCode::ShadowedBodySlots {
                slots_idx,
                publish: false,
            });
        }
        self.routine_top_stmt = top;
        if let Stmt::VarDecl { name, .. } = stmt {
            self.publish_requested_outer_var(name);
        }
        self.fatalize_exempt.truncate(exempt_mark);
    }

    fn compile_stmt_body(&mut self, stmt: &Stmt) {
        if let Some(again) = self.redeclared_variable(stmt) {
            self.compile_redeclaration(again);
            return;
        }
        if let Some(own) = self.native_redeclaration(stmt) {
            self.compile_stmt_body(&own);
            return;
        }
        if let Some(bind) = Self::constant_as_variable_bind(stmt) {
            self.compile_constant_bind(stmt, &bind, false);
            return;
        }
        if let Some((bare, block)) = crate::ast::will_complain::split(stmt) {
            self.compile_complaining_decl(&bare, &block);
            return;
        }
        if self.compile_declaration_bound_to_bind(stmt) {
            return;
        }
        if Self::is_feed_modifier(stmt)
            && let Some(rewritten) = self.hoist_feed_sinks(stmt)
        {
            self.unsunk_tail = self.stmt_unsunk;
            self.compile_stmt(&rewritten);
            return;
        }
        if let Some(rewritten) = self.hoist_elsif_condition_decls(stmt) {
            self.unsunk_tail = self.stmt_unsunk;
            self.compile_stmt(&rewritten);
            return;
        }
        if let Some(rewritten) = self.hoist_loop_condition_decls(stmt) {
            self.unsunk_tail = self.stmt_unsunk;
            self.compile_stmt(&rewritten);
            return;
        }
        if self.hoist_nested_decl_stmt(stmt) {
            return;
        }
        if let Some((decl, assign)) = Self::split_self_reading_container_decl(stmt)
            .or_else(|| Self::split_self_reading_state_decl(stmt))
        {
            self.compile_stmt(&decl);
            self.compile_stmt(&assign);
            return;
        }
        // A statement is an expression-depth boundary: its own operands are
        // one frame below it, and a `Stmt::Expr` root is reset to depth 0
        // below (see `Compiler::expr_depth`).
        let saved = std::mem::replace(&mut self.expr_depth, 1);
        self.emit_lexical_type_shells(stmt);
        let term = self.begin_term_decl_of(stmt);
        let verdicts_before = self.sigilless_bind_verdicts;
        let init_aggregate = self.begin_decl_initializer_aggregate(stmt);
        let kept = self.push_scalar_beside_type(stmt);
        self.compile_stmt_inner(stmt);
        self.pop_scalar_beside_type(kept, Self::declaration_leaves_value(stmt));
        self.note_implicit_slurpy_store(stmt);
        if init_aggregate {
            self.decl_initializer_aggregates.pop();
        }
        // The unit's type shells register after its last leading import.
        if self.type_shells_after != 0 && std::ptr::from_ref(stmt).addr() == self.type_shells_after
        {
            self.type_shells_after = 0;
            for idx in std::mem::take(&mut self.pending_type_shells) {
                self.code.emit(OpCode::RegisterDecl(idx));
            }
        }
        let from_stack = self.sigilless_bind_verdicts > verdicts_before;
        self.sigilless_bind_verdicts = verdicts_before;
        match term {
            Some((name, kind, bound_expr)) => {
                self.end_term_decl(name, kind, bound_expr, from_stack);
            }
            // A verdict nothing pairs with is dropped, never left behind.
            None if from_stack => {
                self.code.emit(OpCode::Pop);
            }
            None => {}
        }
        self.expr_depth = saved;
        self.share_outer_written_decl(stmt);
    }

    /// Record the `@`/`%` name of `my @a = <initializer>` while its initializer
    /// compiles (see `Compiler::decl_initializer_aggregates`). Returns whether a
    /// name was pushed. Kept out of the recursive `compile_stmt`.
    fn begin_decl_initializer_aggregate(&mut self, stmt: &Stmt) -> bool {
        if let Stmt::VarDecl {
            name,
            has_initializer: true,
            ..
        } = stmt
            && name.starts_with(['@', '%'])
        {
            self.decl_initializer_aggregates.push(name.clone());
            return true;
        }
        false
    }

    pub(super) fn compile_stmt_inner(&mut self, stmt: &Stmt) {
        if self.compile_typed_scalar_container(stmt, false) {
            return;
        }
        // See `Compiler::compile_expr` — the declaration side of a BEGIN-time
        // interpolated extended identifier (`my $a:foo«$c» = 1`).
        if adverb_interp::stmt_needs_interp(stmt) {
            match self.resolve_stmt_name(stmt) {
                Ok(resolved) => self.compile_stmt(&resolved),
                Err(err) => self.emit_adverb_name_error(&err),
            }
            return;
        }
        self.note_construct_body_block(stmt);
        if Self::opens_import_scope(stmt) {
            self.note_import_in_scope();
        }
        match stmt {
            // The written-traits record (`ast::routine_trait`) is not code.
            Stmt::Ast(node) if stmt.is_routine_traits() => {
                let _ = node;
            }
            // Only a parse whose tree the RakuAST conversion reads keeps a
            // parser node; every other parse lowers it where it is built.
            Stmt::Ast(_) => {
                debug_assert!(false, "Stmt::Ast reached the compiler");
            }
            Stmt::NestedTypeShells(shells) => {
                for shell in shells {
                    self.emit_nested_type_shell(shell);
                }
            }
            Stmt::UndeclaredRoutine(call) => {
                self.code.emit(OpCode::ThrowUndeclaredRoutine(call.clone()));
            }
            Stmt::BeginPrologueEnd => {
                self.prologue_ended = true;
                self.code.emit(OpCode::EndBeginPrologue);
                self.publish_slot_constants();
            }
            Stmt::RunCheckCode => {
                self.code.emit(OpCode::RunCheckCode);
            }
            Stmt::MainlineStart => {
                self.code.emit(OpCode::MainlineStart);
            }
            Stmt::NestedMethodCapture {
                index,
                group,
                closure,
                routines,
            } => {
                self.compile_expr(closure);
                // The closure holds the value of a constant, not its name.
                let (mut names, mut constants) = (Vec::new(), Vec::new());
                for key in routines {
                    let Some(term) = crate::term_names::term_spelling(key.as_str()) else {
                        names.push(*key);
                        continue;
                    };
                    if let Some(value) = self.constant_value(term).cloned() {
                        constants.push((*key, self.code.add_constant(value)));
                    }
                }
                self.code.emit(OpCode::CaptureNestedMethodEnv(Box::new(
                    crate::opcode::NestedMethodCaptureSpec {
                        index: *index,
                        group: *group,
                        routines: names,
                        constants,
                        import_sets: self
                            .lexical_import_chain
                            .iter()
                            .skip(self.package_import_mark)
                            .rev()
                            .copied()
                            .collect(),
                    },
                )));
            }
            Stmt::Expr(Expr::InfixFunc { .. })
                if self.in_unit_package && crate::parser::stmt_also_is(stmt).is_some() =>
            {
                self.compile_unit_package_also(stmt);
            }
            Stmt::Expr(expr)
                if !Self::require_has_set(expr)
                    && let Some(symbols) = Self::static_require_import(expr) =>
            {
                self.compile_block_require(expr, &symbols);
            }
            Stmt::Expr(expr) => {
                let sunk_term = (!self.stmt_unsunk)
                    .then(|| super::sunk_tail::sunk_block_term(expr))
                    .flatten();
                let expr = sunk_term.as_ref().unwrap_or(expr);
                // See `Compiler::sunk_list_assign_result` — the statement's
                // value is about to be unconditionally discarded below, so a
                // top-level list assignment doesn't need to build its own
                // aliased result list.
                if Self::is_list_assign_call(expr) {
                    self.sunk_list_assign_result = true;
                }
                // A sunk list of plain scalar variables (`($a, $b);`, and the
                // collector that ends a `my ($a, $b) = ...` declaration) never
                // exposes its element containers, so skip the `WrapVarRef`
                // boxing that would otherwise turn each variable's slot into a
                // shared `ContainerRef` cell for good (and push every later
                // plain store to it off the scalar-store fast lane).
                let sunk_var_list = matches!(
                    expr,
                    Expr::ArrayLiteral(items)
                        if !items.is_empty() && items.iter().all(|e| matches!(e, Expr::Var(_)))
                );
                let saved_suppress = self.suppress_list_var_alias;
                self.suppress_list_var_alias |= sunk_var_list;
                // `regex { a };` is a routine: sunk, it matches nothing.
                let tree = match expr {
                    Expr::RegexLiteral { tree, .. } => Some(tree),
                    Expr::Literal(lit) => lit.as_regex().and_then(|regex| regex.source_tree()),
                    _ => None,
                };
                let declared = tree.is_some_and(|tree| tree.declaration_kind.is_some());
                self.with_stmt_root(|c| {
                    if declared {
                        c.compile_expr(expr);
                    } else {
                        c.compile_condition_expr(expr);
                    }
                });
                self.suppress_list_var_alias = saved_suppress;
                self.sunk_list_assign_result = false;
                // Rakudo 6.c never reported a sunk `start` whose exception nobody
                // looked at; the fatal "Unhandled exception in code scheduled"
                // report is a 6.d feature.
                if Self::is_start_call(expr)
                    && !self.stmt_unsunk
                    && !super::compile_inputs::current_language_version_starts_with("6.c")
                {
                    self.code.emit(OpCode::MarkPromiseSink);
                }
                // Assignment statements are wanted, not sunk (rakudo): storing
                // an unhandled Failure via `%h{$k} = ...;` / `@a[$i] = ...;`
                // (also with an `if`/`with` statement modifier) must not throw
                // it — except under `use fatal`, which the opcode handles.
                // Scalar `$x = ...` takes the Stmt::Assign path and already
                // behaves this way.
                // An element bind (`%h<k> := $seq;`) is never sunk either: its
                // value is the bound value itself (#18260), and rakudo leaves
                // a bound Seq unconsumed.
                if Self::stmt_is_pointy_bind_call(expr) || super::sunk_tail::is_unsunk_choice(expr)
                {
                    self.code.emit(OpCode::Pop);
                } else if Self::stmt_value_is_index_bind(expr)
                    || Self::stmt_value_is_assignment(expr)
                    || super::sunk_tail::answers_container(expr)
                {
                    self.code.emit(OpCode::SinkPopAssign);
                } else if self.stmt_unsunk {
                    self.code.emit(OpCode::Pop);
                } else if let Expr::Call { name, .. } = expr {
                    // A routine call's value: whether its `sink` runs depends on
                    // whether the callee hands back a container (#11537).
                    self.emit_sink_pop_call(*name);
                } else if let Expr::LvalueCall { form, .. } = expr {
                    self.emit_sink_pop_call(Symbol::intern(form.name()));
                } else if matches!(expr, Expr::CallOn { target, .. }
                    if matches!(target.as_ref(), Expr::Var(name) if name == "_"))
                {
                    // `.(args);` calls the topic: its Proxy result is not
                    // FETCHed, and a fresh value it answers runs its user
                    // `sink` (#17500).
                    self.code.emit(OpCode::SinkPopKeepProxy(true, true));
                } else if std::mem::take(&mut self.for_modifier_call) {
                    self.code.emit(OpCode::SinkPop(true, true));
                } else if let Some(target) = super::sunk_tail::called_code_object(expr) {
                    self.emit_sink_pop_call_on(target);
                } else if matches!(expr, Expr::MethodCall { .. }) {
                    // A sunk method call's Proxy is not FETCHed: a plain
                    // method already FETCHed what it returned, and an
                    // rw-capable one hands back a container that rakudo
                    // leaves alone in sink context (#22297).
                    self.code.emit(OpCode::SinkPopKeepProxy(
                        Self::stmt_value_may_user_sink(expr),
                        !Self::stmt_value_is_bare_container_read(expr),
                    ));
                } else {
                    self.code.emit(OpCode::SinkPop(
                        Self::stmt_value_may_user_sink(expr),
                        !Self::stmt_value_is_bare_container_read(expr),
                    ));
                }
            }
            // `my \x = …` after a block that uses `x` (`parser::later_vars`):
            // the slot is there, and this gives it what the term is.
            Stmt::Assign {
                name,
                expr,
                op: AssignOp::Bind,
                target_is_sigilless: true,
            } => self.compile_later_term_bind(name, expr),
            // Feed split for an assignment to an already-declared variable:
            // `@x = SOURCE ==> SINK` — the feed operator is at Sequencer precedence
            // (looser than `=`), so it parses as `(@x = SOURCE) ==> SINK`. Relocate
            // the assignment into the feed's textually-left operand and run the feed
            // as a (sink-context) expression statement. (The `my`-declaration form
            // is split in the parser; see decl/my_decl_assign.rs.)
            Stmt::Assign {
                name,
                expr: feed @ Expr::Feed { .. },
                op: AssignOp::Assign,
                target_is_sigilless,
            } if name != "*PID" => {
                let mut feed = feed.clone();
                {
                    let slot = crate::parser::feed_leftmost_operand_mut(&mut feed);
                    let source = std::mem::replace(slot, Expr::Literal(crate::ast::Literal::NIL));
                    *slot = Expr::AssignExpr {
                        // A sigil-less target is spelled by its term key
                        // (ADR-12441).
                        name: if *target_is_sigilless {
                            crate::term_names::bareword_target_key(name)
                        } else {
                            name.clone()
                        },
                        expr: Box::new(source),
                        is_bind: false,
                    };
                }
                self.compile_condition_expr(&feed);
                self.code.emit(OpCode::SinkPop(
                    Self::stmt_value_may_user_sink(&feed),
                    !Self::stmt_value_is_bare_container_read(&feed),
                ));
            }
            Stmt::Block(stmts) => {
                // One lowering, shared with the value position -- see
                // `control_block.rs`.
                self.in_constant_scope(stmts, |c| {
                    c.compile_block_construct(
                        stmts,
                        &None,
                        crate::compiler::control_block::BlockPosition::Statement,
                    );
                });
            }
            Stmt::LoopExitGuard {
                label,
                body_handles,
                leave_first,
                next_ph,
                exit_ph,
            } => {
                let idx = self.code.emit(OpCode::LoopExitGuard {
                    body_end: 0,
                    exit_start: 0,
                    end: 0,
                    label: label.clone(),
                    body_handles: *body_handles,
                    leave_first: *leave_first,
                });
                self.loop_exit_guards
                    .push((idx, next_ph.clone(), exit_ph.clone()));
            }
            Stmt::LoopExitGuardEnd => {
                use crate::opcode::LoopExitGuardField;
                let (idx, next_ph, exit_ph) = self
                    .loop_exit_guards
                    .pop()
                    .expect("LoopExitGuardEnd without an open LoopExitGuard");
                self.code
                    .patch_loop_exit_guard(idx, LoopExitGuardField::BodyEnd);
                for s in &next_ph {
                    self.compile_stmt_of_sunk_block(s);
                }
                self.code
                    .patch_loop_exit_guard(idx, LoopExitGuardField::ExitStart);
                for s in &exit_ph {
                    self.compile_stmt_of_sunk_block(s);
                }
                self.code
                    .patch_loop_exit_guard(idx, LoopExitGuardField::End);
            }
            crate::ast::sequence!(stmts) => {
                self.compile_synthetic_stmt(stmts, matches!(stmt, Stmt::DestructureGroup(_)))
            }
            Stmt::MarkReadonly(name, kind) => {
                let slot = self.local_map.get(name.as_str()).copied();
                // The mark is by name, which a `++` that steps its slot as the
                // declaration left it (`native_int_step_slot`) does not ask for.
                if let Some(desc) =
                    slot.and_then(|slot| self.code.binding_descs.get_mut(slot as usize))
                {
                    desc.flags.note_marked_readonly();
                }
                let idx = self.code.add_constant(Value::str(name.clone()));
                self.code.emit(OpCode::MarkVarReadonly(idx, *kind, slot));
            }
            Stmt::Say(exprs) => {
                self.compile_slurpy_out_args(exprs);
                self.code.emit(OpCode::Say(exprs.len() as u32));
            }
            Stmt::Put(exprs) => {
                self.compile_slurpy_out_args(exprs);
                self.note_printed_operand(exprs);
                self.code.emit(OpCode::Put(exprs.len() as u32));
            }
            Stmt::Print(exprs) => {
                self.compile_slurpy_out_args(exprs);
                self.note_printed_operand(exprs);
                self.code.emit(OpCode::Print(exprs.len() as u32));
            }
            Stmt::Note(exprs) => {
                self.compile_slurpy_out_args(exprs);
                self.code.emit(OpCode::Note(exprs.len() as u32));
            }
            Stmt::VarTrait { name, op } => self.compile_var_trait_stmt(name, op),
            Stmt::VarDecl {
                marks,
                name,
                expr,
                type_constraint,
                is_state,
                is_our,
                is_dynamic,
                is_export,
                export_tags,
                custom_traits,
                has_initializer,
                constant,
                bind,
                where_constraint,
                anonymous: _,
            } => {
                if marks.in_package_too {
                    self.compile_repeated_constant(stmt, name, *constant);
                    return;
                }
                // `my ::T $x` declares the type `T` too. The declaration of `T`
                // itself is spelled `::T T` and has no constraint.
                let captured = type_constraint
                    .as_deref()
                    .and_then(crate::qualified::type_capture_name);
                let type_constraint = if captured == Some(name.as_str()) {
                    &None
                } else {
                    if let Some(captured) = captured {
                        self.compile_stmt(&crate::rakuast::signature_expand::unbound_capture(
                            captured,
                        ));
                    }
                    type_constraint
                };
                self.note_call_result(name, expr);
                if name.starts_with("__mutsu_idx_") {
                    self.note_held_key(name, expr);
                }
                // A member of `my ($*x, @*y)` has the twigil but not the flag.
                let is_dynamic = &(*is_dynamic || super::body_scans::has_dynamic_twigil(name));
                let cells = self.stored_source(name, bind.is_some() || marks.bound, expr);
                let expr = cells.as_ref().unwrap_or(expr);
                // ADR-19656: `my &f` declares the routine name `f` too.
                if let Some(routine) = name.strip_prefix('&') {
                    self.trir_forward_declare(crate::symbol::Symbol::intern(routine), None);
                }
                self.note_nqp_fresh_hash_decl(name, bind.is_some(), expr);
                self.note_copied_list(name, bind.is_some() || marks.bound, expr);
                self.next_try_decays_failure =
                    !name.starts_with(['@', '%', '&']) && matches!(expr, Expr::Try { .. });
                // `use variables :D/:U` adds its implicit smiley to the
                // declared type before anything below reads it (#9990).
                let pragma_type_constraint = self
                    .variables_pragma_constraint(
                        name,
                        *is_our,
                        type_constraint.as_deref(),
                        *constant,
                    )
                    .map(Some);
                let type_constraint = pragma_type_constraint.as_ref().unwrap_or(type_constraint);
                // A lexical class spelled like a core type (`my class Int`)
                // names the declared class, not the core one (#22286).
                let shadowed_core_constraint = type_constraint
                    .as_deref()
                    .and_then(|tc| self.shadowed_core_type_constraint(tc))
                    .map(Some);
                let type_constraint = shadowed_core_constraint.as_ref().unwrap_or(type_constraint);
                let named_coercion = Self::named_coercion_constraint(type_constraint);
                let type_constraint = named_coercion.as_ref().unwrap_or(type_constraint);
                // ADR-0061: `my $self` declares the reserved lexical key, unless
                // this routine's signature already declares a `$self` parameter
                // (a redeclaration, which then shares that parameter's binding).
                let name = &name.to_string();
                // A sigil-less `constant b` is a TERM, a different symbol from
                // a same-named `$b`; it is stored under its term-namespace key
                // (`runtime::term_names`, #9962) so the two never share a local
                // slot or an `env` entry. `spelled` keeps the name the program
                // writes, for everything that tracks the constant BY that name
                // (bareword resolution, redeclaration, exports, the package
                // store); `name` is the storage key from here on.
                // A sigilless declaration (`my \x`, a `with`/`if` pointy `-> \x`)
                // is a term too, and lives under the same key (ADR-12441).
                let spelled = name;
                let term_storage;
                let declares_term =
                    marks.term != TermMark::No && !name.starts_with(['$', '@', '%', '&', '\\']);
                let name =
                    if declares_term || crate::term_names::is_term_constant_decl(name, *constant) {
                        term_storage = crate::term_names::term_key(name);
                        &term_storage
                    } else {
                        name
                    };
                // Whether the declared name is a sigilless binding in scope (a
                // readonly `my \x`, registered before its declaration, or a
                // multi-parameter `for` loop's `-> \k`, which the parser already
                // spells by its term key): it binds the value itself, with no
                // Scalar container. A `my $x` beside such an `x` is a variable
                // of its own, which has one (#24385).
                let binds_term =
                    (declares_term || marks.sigilless_decl || spelled.starts_with('\\'))
                        && self
                            .sigilless_locals
                            .contains(spelled.strip_prefix('\\').unwrap_or(spelled));
                // The declaration's own `:=` bind: a mark on THIS declaration,
                // so the RHS compiled below cannot hand it to a nested `my`
                // (e.g. `@state` in `my @x := do { my uint8 @state = 0..255;
                // ...; @state }`).
                let bind_vardecl = marks.bound;
                let sigilless_bind_vardecl = bind_vardecl && marks.sigilless_decl;
                // `my &infix:<+> = ...` installs a user operator just like a
                // `sub infix:<+>` does — disable constant folding (ADR-0006 §2.1).
                self.note_operator_decl(name);
                // Record this declaration for an enclosing scope-isolating
                // do-block (string-interpolation `{...}`) so it can revert
                // exactly its own block-local declarations on exit.
                self.record_block_decl(name);
                // Record the block's own `my` bindings so the closure-exit
                // caller-writeback scan can tell them apart from mutated
                // captured outers (see CompiledCode::my_declared_sym).
                // `state`/`our`/dynamic declarations intentionally outlive or
                // cross the frame and are excluded.
                if !*is_state && !*is_our && !*is_dynamic && !name.starts_with('*') {
                    self.code.my_declared_sym.insert(Symbol::intern(name));
                } else if !*is_state && !*is_our && name.starts_with('*') {
                    // A `my $*x` REdeclaration is block/invocation-scoped just
                    // like a plain `my`, but lives in its own set — see
                    // `CompiledCode::dynamic_declared_sym`. Consumed by the
                    // map/grep inline-loop save/restore and the closure-exit
                    // caller-writeback scan so the fresh binding never leaks
                    // out of the frame that made it, while a plain `$*x = ...`
                    // write-through (not a declaration) still propagates.
                    // BOTH env spellings are recorded: every dynamic write
                    // maintains a `$*x` twin key alongside `*x`
                    // (`set_env_with_main_alias_sym`'s `twigil_dynamic_alias`
                    // mirror), and a read of `*x` falls back to `$*x`, so
                    // restoring/skipping only the bare key would leave the
                    // declaration readable through the twin.
                    self.code.dynamic_declared_sym.insert(Symbol::intern(name));
                    if self.decl_scope_depth == 0 {
                        self.code
                            .dynamic_toplevel_declared_sym
                            .insert(Symbol::intern(name));
                    }
                    self.code
                        .dynamic_declared_sym
                        .insert(Symbol::intern(&format!("${}", name)));
                }
                let owned_type_constraint = self
                    .where_constraint_subset(name, where_constraint.as_deref(), type_constraint)
                    .or_else(|| type_constraint.clone());
                let owned_type_constraint = match owned_type_constraint {
                    Some(tc) if tc.starts_with("::") || tc.contains("(::?CLASS") => {
                        Some(self.captured_decl_type(&tc))
                    }
                    // `my Mu $x := EXPR`: a `:=` declaration checks only the
                    // binding against its constraint, and every value binds to
                    // `Mu`. The declared type is unobservable after the bind --
                    // `.VAR` is the bound value or container, and a later
                    // rebind checks against `Mu` exactly as an untyped `$x`
                    // does -- so the declaration compiles as `my $x := EXPR`,
                    // without the type ops' registry and env work.
                    Some(tc)
                        if self.mu_constraint_is_unobservable_bind(
                            &tc,
                            name,
                            *bind,
                            marks,
                            *is_state || *is_our || *is_dynamic || constant.is_some(),
                        ) =>
                    {
                        None
                    }
                    // A constraint naming a `constant` type alias is its
                    // target, settled here as rakudo settles it at compile
                    // time (#13728).
                    Some(tc) => Some(self.resolve_type_alias_constraint(&tc)),
                    None => None,
                };
                let type_constraint = &owned_type_constraint;
                // X::Dynamic::Package / X::Dynamic::Postdeclaration checks (see
                // `check_dynamic_var_decl_errors` doc comment).
                if self.check_dynamic_var_decl_errors(name) {
                    return;
                }
                // Track constant declarations so the compiler can avoid itemizing
                // them in `for` loops (constants have no Scalar container).
                let is_constant_decl = constant.is_some();
                if is_constant_decl
                    && !spelled.starts_with(['$', '@', '%', '&'])
                    && let Expr::BareWord(target) = expr
                {
                    // A bare type object on the RHS makes this constant a
                    // type alias. Keep the spelling for runtime diagnostics,
                    // but let native storage and arithmetic use its target.
                    self.type_aliases.insert(spelled.clone(), target.clone());
                }
                // A `constant` that shadows an outer constant of the same name
                // (in an enclosing block or closure) is a fresh lexical binding,
                // not a reassignment of the outer package symbol. It must read
                // from its own local slot only and must NOT clobber the outer
                // constant's shared package store (`SetGlobalRaw`). Detect the
                // shadow *before* inserting this decl into the in-scope set — a
                // same-scope duplicate errors as X::Redeclaration below, so a hit
                // here is always an outer shadow.
                // `constant $z` is another name than `constant z`: both are
                // spelled `z` here, and the sigil tells them apart.
                let constant_key = match constant {
                    Some(crate::ast::ConstantSigil::Scalar) => scalar_constant_key(spelled),
                    _ => spelled.clone(),
                };
                let shadows_outer_constant = is_constant_decl
                    && (self.constant_vars_in_scope.contains(&constant_key)
                        || self.outer_constant_names.contains(&constant_key));
                if is_constant_decl {
                    // X::Redeclaration on a duplicate same-scope `constant` is only
                    // fired when the *sigil* matches. mutsu's AST strips the `$`
                    // from a scalar constant name, so `constant sym` (sigilless)
                    // and `constant $sym` (scalar) both arrive here as "sym"; firing
                    // on the bare name alone would wrongly reject that legal pair
                    // (see roast S06-operator-overloading/sub.t). Key the
                    // duplicate-detection set by the source sigil so only true
                    // same-sigil redeclarations are caught.
                    let redecl_key = format!(
                        "{}{}",
                        constant.map_or("", crate::ast::ConstantSigil::as_str),
                        spelled
                    );
                    if !self.constant_vars_current_scope.insert(redecl_key) {
                        self.emit_redeclaration(spelled.trim_start_matches(['$', '@', '%', '&']));
                        return;
                    }
                    if constant.is_some_and(|sigil| sigil.as_str().is_empty())
                        && !spelled.starts_with(['$', '@', '%', '&'])
                        && !self.claim_type_name(spelled, TypeDeclKind::Constant)
                    {
                        return;
                    }
                    self.constant_vars.insert(spelled.clone());
                    // An inner constant shadows a sigilless variable and an
                    // enclosing `my class` of the same spelling in turn.
                    if constant_key == *spelled {
                        self.hide_term(spelled);
                    }
                    self.lexical_type_shadows.remove(spelled.as_str());
                    // A `constant` with a compile-time-constant scalar value is
                    // inlined at its read sites (ADR-0006 §2.2).
                    self.note_constant_decl(&constant_key, expr);
                    self.note_native_constant(&constant_key, type_constraint.as_deref());
                    self.constants_declared.insert(constant_key.clone());
                    self.constant_vars_in_scope.insert(constant_key);
                } else if !self
                    .local_map
                    .contains_key(crate::term_names::term_key(name).as_str())
                {
                    // An ordinary `my`/`state` of the same spelling shadows a
                    // same-sigil constant (`constant $DEBUG` / `my $DEBUG`):
                    // stop inlining it. A sigil-less `constant DEBUG` of THIS
                    // unit is a different symbol from `$DEBUG` (#9962) and
                    // keeps its value; one inherited from an enclosing unit is
                    // conservatively forgotten, which only costs the inlining —
                    // the bareword still resolves to the term at run time.
                    self.forget_constant(name);
                    self.forget_constant(&scalar_constant_key(name));
                }
                // X::ParametricConstant: typed @/% constants are forbidden
                if is_constant_decl
                    && type_constraint.is_some()
                    && (name.starts_with('@') || name.starts_with('%'))
                {
                    let err = Value::make_instance(
                        Symbol::intern("X::ParametricConstant"),
                        std::collections::HashMap::new(),
                    );
                    let idx = self.code.add_constant(err);
                    self.code.emit(OpCode::LoadConst(idx));
                    self.code.emit(OpCode::Die {
                        user_throw: false,
                        list_arg: false,
                    });
                    return;
                }
                // Raku: redeclaring an existing same-scope `my` variable WITHOUT
                // an explicit initializer (`my $f` / `my Int $f`) is a no-op — the
                // variable keeps its current value (only a "Redeclaration of symbol"
                // warning would be emitted). A redeclaration WITH an initializer
                // (`my $f = 10`) still runs the assignment. `state`/`our`/`constant`
                // and `:=` binds have their own semantics and are excluded; a
                // `where`-constrained decl is desugared into a subset above and must
                // run. Tracking per-scope `my` names lets the bare-redeclaration
                // case suppress the reset that would otherwise clobber the value.
                let is_plain_my = !*is_state
                    && !*is_our
                    && !is_constant_decl
                    && !bind_vardecl
                    && where_constraint.is_none();
                if bind_vardecl && !*is_state && !*is_our {
                    self.bound_vars_current_scope.insert(name.clone());
                }
                if is_plain_my {
                    let has_init = *has_initializer;
                    // Only the default-init form (a bare `my $f;` / `my Int $f;` /
                    // `my @a;` / `my %h;`, whose RHS is the synthesized empty type
                    // default — see `Compiler::is_synthesized_decl_default`) is a
                    // value-preserving no-op. A decl with a real RHS expression —
                    // including internal desugared temps like
                    // `@__destructure_tmp__` (an `Expr::ArrayLiteral`) that
                    // legitimately re-run on each `my (...)` destructure — must always
                    // execute.
                    // A native-typed `my int $x;` has the type's zero as its synthesized
                    // default (`0`, `0e0`, `""`), so it is the same bare redeclaration.
                    let native_default = type_constraint
                        .as_deref()
                        .is_some_and(crate::native_types::is_native_type_name);
                    let is_default_init =
                        !has_init && (native_default || Self::is_synthesized_decl_default(expr));
                    let already_declared = !self.my_vars_current_scope.insert(name.clone());
                    if already_declared && is_default_init {
                        return;
                    }
                    // Two `my $x` in one scope are one variable: the second
                    // initializer is assigned to it, so a closure made in
                    // between, or a name bound to it, sees the new value. A
                    // declaration with a type or a trait still makes its own.
                    // The parameters of an inlined block (`for @a -> ($x, $y)`)
                    // are declared here too, with a value but no initializer:
                    // they are variables of that block.
                    let ordinary = (has_init || is_default_init)
                        && !declares_term
                        && !binds_term
                        && !marks.begin_static
                        && !*is_dynamic
                        && !name.starts_with('&');
                    if ordinary {
                        let first = self.assigned_my_vars.insert(name.clone());
                        if !first
                            && has_init
                            && type_constraint.is_none()
                            && custom_traits.is_empty()
                        {
                            self.compile_stmt(&Stmt::Assign {
                                name: name.clone(),
                                expr: expr.clone(),
                                op: AssignOp::Assign,
                                target_is_sigilless: false,
                            });
                            return;
                        }
                    }
                }
                // The BEGIN copy of a block's declaration binds the variable to
                // its static cell: it is that scope's own `my` all the same, so
                // a sub registered there captures it (#23430).
                if marks.begin_static && !is_plain_my && !*is_state && !*is_our {
                    self.my_vars_current_scope.insert(name.clone());
                }
                let is_dynamic = *is_dynamic || self.var_is_dynamic(name);
                let name_idx = self.code.add_constant(Value::str(name.clone()));
                // The BEGIN prologue's declaration-only half of `my &f := ...`
                // declares the name early; the whole binding declaration later
                // in the remainder is what binds it (#16351).
                if name.starts_with('&') {
                    if marks.static_bind_half {
                        self.static_half_amp.insert(name.clone());
                    } else {
                        self.static_half_amp.remove(name.as_str());
                    }
                }
                // The parser marks a declaration whose initializer reads the
                // new binding (`my $x = do { $x }`, `my $*X = $*X + 1`, #9770).
                let init_sees_self =
                    !*is_state && !*is_our && !is_constant_decl && marks.init_sees_self;
                // `my @*x = f()` / `my %*x = f()`: the fresh empty container is
                // already the dynamic binding a callee of the initializer sees
                // (the outer or absent one must not show through).
                let dynamic_coll_decl = is_dynamic
                    && !*is_state
                    && !*is_our
                    && !is_constant_decl
                    && (name.starts_with("@*") || name.starts_with("%*"));
                let reset = if init_sees_self || dynamic_coll_decl {
                    DeclReset::Shadow
                } else if !*is_state
                    && !*is_our
                    && !is_constant_decl
                    && !name.starts_with('@')
                    && !name.starts_with('%')
                {
                    DeclReset::Fresh
                } else {
                    DeclReset::Keep
                };
                let has_default_trait = custom_traits.iter().any(|(n, _)| n == "default");
                // The static half of a `:D` scalar holds its type object, which
                // the constraint rejects: register the constraint after the
                // store, as for an `is default` trait.
                let defer_type_constraint = has_default_trait || marks.begin_static_definite;
                let shadows_by_name = !self.local_map.contains_key(name.as_str())
                    && (self.by_name_for_params.iter().any(|p| p == name)
                        || self.enclosing_scope_may_declare(name));
                // `my Str $x := @a[0]`: the declared type checks the bound
                // value only. The name then holds the bound container, whose
                // own constraint governs a later store (rakudo stores `5`
                // into the element), so the declaration registers no
                // constraint for the slot (#22306). A native type has no
                // container to bind and keeps its constraint.
                let bound_scalar_container = (bind_vardecl
                    || *bind == Some(crate::ast::bind_decl::BindKind::Scalar))
                    && !name.starts_with(['@', '%', '&'])
                    && !marks.sigilless_decl
                    && !*is_our
                    && !is_constant_decl
                    && type_constraint
                        .as_ref()
                        .is_some_and(|tc| !self.is_native_type_constraint(tc.as_str()));
                // From here on the name denotes the new variable, its own
                // initializer included (`outer_hidden_ahead`).
                if let Some(frame) = self.local_scopes.last_mut()
                    && !frame.declares(name)
                {
                    std::rc::Rc::make_mut(frame).note_predeclared(name, *is_our);
                }
                let set_var_dynamic_idx = self.code.emit(OpCode::SetVarDynamic {
                    name_idx,
                    dynamic: is_dynamic,
                    local_slot: None,
                    reset,
                    // The early registration below is the very next op.
                    type_follows: !defer_type_constraint
                        && !bound_scalar_container
                        && type_constraint.is_some(),
                    bind_declaration: bind_vardecl
                        || *bind == Some(crate::ast::bind_decl::BindKind::Scalar),
                    shadows_by_name,
                });
                let has_explicit_initializer = *has_initializer;
                // `my @a is SomeType = RHS` / `my %h is SomeType = RHS`: if
                // SomeType turns out to be a custom container (a class or role
                // with its own `STORE`), Raku feeds the RHS *as written* to
                // `STORE` — `= 'x'` passes `'x'`, `= 'x','y'` passes the List.
                // `SetLocal` coerces both into a 1-/2-element Array, so the
                // non-`state` store keeps the raw value on the stack for the
                // first type-named trait's `ApplyVarTrait`, which the trait loop
                // below always emits.
                let stash_raw_init = !*is_state
                    && has_explicit_initializer
                    && (name.starts_with('@') || name.starts_with('%'))
                    && custom_traits
                        .iter()
                        .any(|(t, _)| Self::is_type_named_trait(t));
                let preapply_container_default = has_default_trait
                    && has_explicit_initializer
                    && (name.starts_with('@') || (name.starts_with('%') && !stash_raw_init))
                    && !bind_vardecl
                    && !is_constant_decl;
                // Of a trait written twice, the later one counts.
                let default_trait_expr =
                    custom_traits
                        .iter()
                        .rev()
                        .find_map(|(trait_name, trait_arg)| {
                            if trait_name == "default" {
                                trait_arg.as_ref()
                            } else {
                                None
                            }
                        });
                // Register type constraint early (for assignment checking) unless
                // `is default` trait is present — in that case defer until after
                // the trait is applied so the default value can be set first.
                if bound_scalar_container {
                    self.note_untyped_local_declaration(name);
                } else if !defer_type_constraint && let Some(tc) = type_constraint {
                    let tc_idx = self.code.add_constant(Value::str(tc.clone()));
                    self.emit_set_var_type(name, name_idx, tc_idx, *is_our);
                }
                // A declaration without one says so: a store into this slot has
                // no constraint, whatever a same-named variable elsewhere
                // recorded (ADR-13757).
                // An untyped scalar `our $x` says so too, for the slot of its
                // short name; the package variable's cell checks its own type.
                if type_constraint.is_none()
                    && (!*is_our || Self::is_simple_scalar_store_name(name))
                {
                    if (bind_vardecl || bind.is_some())
                        && (name.starts_with('@') || name.starts_with('%'))
                    {
                        // `my @a := <typed container>`: the binding carries
                        // the container's constraint by name, so the slot is
                        // declared but not untyped.
                        self.note_declared_local(name);
                    } else {
                        self.note_untyped_local_declaration(name);
                    }
                }
                // Record type constraint for compile-time literal type checks
                if let Some(tc) = type_constraint
                    && !bound_scalar_container
                {
                    self.local_types
                        .insert(name.clone(), self.resolve_type_alias_constraint(tc));
                } else {
                    // An untyped `my $x` (or `our $x`) shadows an outer typed `$x` for the
                    // rest of its scope: the outer declaration's type (a
                    // native `int`) must not decide how this one is read
                    // (#21120). The block's exit restores the outer entry.
                    self.local_types.remove(name.as_str());
                }
                let is_alias = bind.is_some() || marks.bound || marks.sigilless_decl;
                let term =
                    marks.sigilless_decl || marks.term == crate::ast::var_marks::TermMark::Bound;
                // A constant is noted with its own declaration above.
                if !is_constant_decl {
                    self.note_native_view(name, term, is_alias.then_some(expr));
                }
                if !name.starts_with(['@', '%', '&'])
                    && !marks.signature_element
                    && !*is_our
                    && !*is_state
                    && type_constraint
                        .as_ref()
                        .is_some_and(|tc| self.is_native_type_constraint(tc.as_str()))
                {
                    self.boxed_native_scalars.insert(name.clone());
                } else {
                    self.boxed_native_scalars.remove(name.as_str());
                }
                // For state variables, emit a guard that skips the RHS evaluation
                // when the state is already initialized (avoiding side effects).
                // Skip the guard if the RHS contains nested state declarations
                // (e.g. `state $a = state $b = 42`) since the inner state var
                // needs its StateVarInit to run on every call.
                let state_guard_idx = if *is_state && !Self::expr_has_state_decl(expr) {
                    // Guard and initializer share one compilation-owned site.
                    let key_sym = self.state_var_key(name, marks, self.code.ops.len());
                    let guard_idx = self.code.emit(OpCode::StateVarInitGuard(key_sym, 0));
                    Some((guard_idx, key_sym))
                } else {
                    None
                };
                // A bare `our` declaration (no initializer) loads the existing
                // package variable instead of resetting it, so `our $x = 3; ...
                // our $x` preserves the 3.
                //
                // Containers count too, and for them the reset is not merely a
                // redeclaration concern: a `BEGIN` phaser body runs BEFORE the
                // declaration statement it precedes in the source, so `our %H;
                // BEGIN %H = (...)` wrote a populated hash that the declaration
                // then overwrote with the parser's synthesized empty default —
                // silently, with no error (#7953). The synthesized defaults are,
                // by sigil: `Literal(Nil)` for `$`/`&`, an empty `Literal(Array)`
                // for `@`, and an empty `Expr::Hash` for `%`. A real initializer
                // — including an explicit `our %H = ()` — sets the
                // declaration's `has_initializer` and must still run.
                let is_our_bare_decl =
                    *is_our && Self::is_synthesized_decl_default(expr) && !*has_initializer;
                // A scalar `:=` bind to a Positional makes the scalar a
                // non-container alias; record it so SetLocal can mark it
                // decontainerized (so `@a = $bound` flattens, not itemizes).
                // The parser tags such binds with the internal `__scalar_bind`
                // trait.
                let scalar_bind_decont = matches!(
                    bind,
                    Some(
                        crate::ast::bind_decl::BindKind::Scalar
                            | crate::ast::bind_decl::BindKind::Code
                    )
                );
                // Capture whether this is a `:=` bind of an `@`/`%` container var
                // *before* the RHS-compilation branches below consume `bind_vardecl`.
                // Used by the `our` global store to skip the readonly check (the
                // var was marked readonly purely as a bind signal).
                let is_bound_container_vardecl =
                    bind_vardecl && (name.starts_with('@') || name.starts_with('%'));
                // Track whether this declaration provably denotes a value with
                // no container behind its own items: a `:=` bind of an `@`
                // name to an immutable Positional (`my @a := (1,2,3)`), or a
                // plain scalar/sigilless name — bound or plain-assigned,
                // either aliases the same value — holding one
                // (`my $s = (1,2,3).Seq`). Read back by
                // `Compiler::receiver_provably_yields_bare_items` so
                // `@a.map({$_=5})`/`for @a {$_=5}` refuse the same way the
                // direct literal already does (issue #7556 section A). Every
                // declaration of `name` updates or clears the entry, and the
                // matching `Stmt::Assign` arm does the same for a later plain
                // reassignment or a bare `:=` rebind, so a stale fact cannot
                // survive either (`my @a := (1,2,3); @a := @mutable` must NOT
                // keep refusing). `%`-sigiled names are deliberately excluded:
                // nothing on the lookup side (`ArrayVar`/`Var`) ever queries
                // one, and including it would risk colliding with an
                // unrelated `$`-name sharing the same bare spelling. See
                // `provably_bare_receiver_vars`'s own doc for the scoping.
                let is_plain_scalar_decl =
                    !name.starts_with('@') && !name.starts_with('%') && !name.starts_with('&');
                let is_bound_array_vardecl = bind_vardecl && name.starts_with('@');
                if is_plain_scalar_decl || is_bound_array_vardecl {
                    let bare = Self::value_expr_denotes_bare_receiver(expr);
                    // See the matching `Stmt::Assign` arm for why the key
                    // allocation is skipped when there's nothing to remove.
                    if bare || !self.provably_bare_receiver_vars.is_empty() {
                        let key = if is_bound_array_vardecl {
                            name.clone()
                        } else {
                            format!("${name}")
                        };
                        if bare {
                            self.provably_bare_receiver_vars.insert(key);
                        } else {
                            self.provably_bare_receiver_vars.remove(&key);
                        }
                    }
                }
                // A scalar `:=` bind (`my $x := EXPR`). Captured before the RHS
                // branches consume `bind_vardecl`; recorded on the CompiledCode so
                // `compute_free_vars` can vouch for it despite it reaching a call as
                // an argument (an immutable binding never goes stale). Both the
                // bound form (`my $x := $y`, sets `bind_vardecl`) and the inline
                // `__scalar_bind` trait form (`my $x := my $y`) count.
                let is_scalar_colon_bind = (bind_vardecl || scalar_bind_decont)
                    && !name.starts_with('@')
                    && !name.starts_with('%')
                    && !name.starts_with('&');
                // `my $x := $y.item` binds to `$y`'s container (#23831).
                let item_source = is_scalar_colon_bind
                    .then(|| Self::container_behind_item(expr))
                    .flatten();
                let expr = item_source.unwrap_or(expr);
                // `my %m is Map = @a[0, 1]` keeps the containers of the list.
                let map_entries = (stash_raw_init
                    && custom_traits.iter().any(|(t, a)| t == "Map" && a.is_none()))
                .then(|| super::list_item_cells::map_entries_source(expr))
                .flatten();
                let expr = map_entries.as_ref().unwrap_or(expr);
                // `my $x := <value>` / `my $x := <readonly alias>` binds no
                // container: a call argument `$x` is a value (ADR-19693 D2).
                // Asked before the declaration is in scope.
                let readonly_scalar_bind = (is_scalar_colon_bind
                    && !*is_state
                    && !*is_our
                    && !is_dynamic
                    && constant.is_none()
                    && self.scalar_bind_is_readonly(name, expr))
                    // So does a readonly `if`/`with` pointy parameter (#20922).
                    || (marks.pointy_readonly && self.pointy_param_is_readonly(name));
                // A body `my $x` shadowing a container-less `$x` parameter is
                // an ordinary Scalar container again.
                self.decont_scalar_params.remove(name.as_str());
                self.nominal_scalar_params.remove(name.as_str());
                self.readonly_scalar_params.remove(name.as_str());
                // A `constant` initializer is evaluated at BEGIN (compile) time,
                // so an uncaught exception while evaluating it surfaces as
                // X::Comp::BeginTime (with the original exception nested). Wrap
                // the RHS evaluation in a CheckPhaser scope so the top-level run
                // loop re-wraps any throw. Placed AFTER the X::Redeclaration /
                // X::ParametricConstant early-returns above so those compile-time
                // errors are not themselves wrapped.
                // The new binding is in scope for its own initializer, so a
                // nested block there that reads it (`my $x = do { $x }`,
                // `my $x = sub { $x }`) must resolve `$x` to the new slot, not
                // to a shadowed outer `$x`. (A direct `my $x = $x` never gets
                // here: the parser rejects it with
                // X::Syntax::Variable::Initializer.) Any other declaration is
                // declared after its initializer, which compiler-synthesized
                // self-copies (`-> $_ is copy` lowers to `my $_ = $_`) rely on.
                self.keep_my_and_our_slots_apart(name, *is_our);
                let early_slot = (init_sees_self
                    || (marks.init_sees_self && name.starts_with('&'))
                    || preapply_container_default)
                    .then(|| match *is_state {
                        true => self.declare_state_local(name, marks),
                        false => self.declare_marked_local(name, marks),
                    });
                let declaring_scope =
                    (self.enclosing_scopes.len() + self.local_scopes.len()).saturating_sub(1);
                self.decl_in_flight = (early_slot.is_none() && !*is_our && !*is_state)
                    .then(|| (name.clone(), declaring_scope));
                if preapply_container_default {
                    let slot = early_slot.expect("defaulted container has an early slot");
                    self.emit_default_before_initializer(
                        name_idx,
                        slot,
                        name.starts_with('%'),
                        default_trait_expr,
                    );
                    // The default is in place, so the constraint the deferred
                    // registration below would add can be registered now: a
                    // `state Int @a` container is tagged with its element type
                    // by `StateVarInit`, which runs before that registration, and
                    // a hash checks the initializer's keys and values against it.
                    if (*is_state || name.starts_with('%'))
                        && let Some(tc) = type_constraint
                    {
                        let tc_idx = self.code.add_constant(Value::str(tc.clone()));
                        self.emit_set_var_type(name, name_idx, tc_idx, *is_our);
                    }
                }
                let constant_init_phaser_start = if is_constant_decl {
                    Some(self.code.emit(OpCode::CheckPhaserStart {
                        end_ip: 0,
                        is_begin: true,
                        scope: 0,
                        // The constant initializer's value is left for the
                        // store below, so this region must not be skipped.
                        skip_on_restart: false,
                    }))
                } else {
                    None
                };
                if is_our_bare_decl {
                    let qualified = self.qualify_our_storage_name(spelled, name);
                    let idx = self.code.add_constant(Value::str(qualified));
                    self.code.emit(OpCode::GetOurVar(idx));
                } else if bind_vardecl
                    && !Self::aggregate_bind_takes_item_value(name, expr)
                    && (!name.starts_with('@') && !name.starts_with('%')
                        || Self::is_simple_var_expr(expr)
                        // `my @slice := @array[1,2]` (an `@`-sigil bind to an
                        // array index/slice expression) must promote each
                        // indexed element to a shared `ContainerRef` cell —
                        // same autovivify-lazy + terminal machinery as a
                        // scalar element bind (`$x := @a[1]`) — so that a
                        // later whole-array assignment (`@slice = ...`)
                        // writes through the source array at a FIXED arity
                        // instead of snapshotting a disconnected copy.
                        || (name.starts_with('@')
                            && matches!(expr, Expr::Index { is_positional: true, .. })))
                {
                    // `:=` binding for VarDecl: use compile_call_arg so WrapVarRef
                    // is emitted and the VM can set up aliases.  For @/% targets,
                    // only emit WrapVarRef when the RHS is a simple variable.
                    self.scalar_bind_autovivify = true;
                    self.bind_terminal = true;
                    // A DECLARATION bind settles the new name's writability
                    // from what the RHS denotes, so an immutable `List`
                    // element must not be promoted to a private cell — for the
                    // sigilless spelling (`my \a := (5, 6)[0]`) and for the
                    // `$`-sigil one (`my $x := (5, 6)[0]`) alike.
                    //
                    // The signal is `scalar_bind_decont`, i.e. the parser's
                    // `__scalar_bind` tag, NOT `bind_vardecl`: a multi-
                    // parameter loop chunk is desugared into the very same
                    // `SyntheticBlock([bound VarDecl])` shape (see
                    // `build_for_bind_stmts`) and DOES depend on the promotion
                    // to refresh its parameter each iteration. Only a
                    // declaration the parser itself tagged is a declaration
                    // bind. (`@`/`%` targets never carry the tag; they alias
                    // the whole container and keep the promotion too.)
                    self.raw_list_elem_terminal = sigilless_bind_vardecl || scalar_bind_decont;
                    self.bind_target_direct = true;
                    if let Some(source) = self.imported_var_source.take() {
                        self.code.emit(match source {
                            ImportedVarSource::Module {
                                module_idx,
                                name_idx,
                            } => OpCode::GetImportedVar {
                                module_idx,
                                name_idx,
                            },
                            ImportedVarSource::Hook { set_idx, name_idx } => {
                                OpCode::GetHookExport { set_idx, name_idx }
                            }
                        });
                    } else if let Some(module) = &marks.imported_from {
                        // The variable a `use` of a package body imports.
                        let module_idx = self.code.add_constant(Value::str(module.to_string()));
                        let key = if marks.sigilless_decl {
                            // Fixed once imported, as `bind_block_imported_vars`
                            // says of a block's `use`.
                            let bare = name.strip_prefix('\\').unwrap_or(name);
                            self.imported_terms.insert(bare.to_string());
                            self.body_imported_terms.insert(bare.to_string());
                            crate::term_names::bareword_target_key(name)
                        } else {
                            name.clone()
                        };
                        let name_idx = self.code.add_constant(Value::str(key));
                        self.code.emit(OpCode::GetImportedVar {
                            module_idx,
                            name_idx,
                        });
                    } else if sigilless_bind_vardecl
                        && let Expr::BareWord(src) = expr
                        && self
                            .for_param_names
                            .iter()
                            .any(|p| p.strip_prefix('\\') == Some(src.as_str()))
                        && !self.local_map.contains_key(src.as_str())
                    {
                        // `my \q = p` over a sigilless `for` parameter: `q` is the
                        // element's own cell, like `$x := p` (#14797).
                        let src_idx = self.code.add_constant(Value::str(format!("\\{src}")));
                        self.code.emit(OpCode::GetCallTempRaw(src_idx));
                    } else if sigilless_bind_vardecl
                        && let Some(source) = Self::itemized_container_source(expr)
                    {
                        self.compile_call_arg(source);
                        self.code.emit(OpCode::ItemizeContainer);
                    } else {
                        self.compile_call_arg(expr);
                        if item_source.is_some() {
                            self.code.emit(OpCode::ItemizeContainer);
                        } else if sigilless_bind_vardecl {
                            self.emit_item_container();
                        }
                    }
                    self.scalar_bind_autovivify = false;
                    self.bind_terminal = false;
                    self.raw_list_elem_terminal = false;
                } else if scalar_bind_decont
                    && (item_source.is_some()
                        || matches!(expr, Expr::ArrayVar(_) | Expr::HashVar(_))
                        // `my &d := &c` binds the container of the variable
                        // `&c`. The name of a routine has none.
                        || self.code_variable_key(expr).is_some()
                        // `my $k := $x = 4` binds `$x`'s container.
                        || crate::ast::bind_decl::assigns_a_container(expr)
                        // `my $x := 0 ^^ $y`
                        || super::container_choice::xor_as_conditional(expr)
                            .is_some_and(|choice| self.is_container_choice(&choice))
                        || matches!(expr, Expr::DoStmt(s) if matches!(s.as_ref(), Stmt::VarDecl { .. }))
                        // A parenthesized or block-valued source (`(%h<k>)`,
                        // `do { ...; %h<k> }`) denotes the container of its
                        // tail: bind through it like the bare element (#14618).
                        || (!name.starts_with('@')
                            && !name.starts_with('%')
                            && Self::is_bind_container_block(expr))
                        // A bind whose source is a SIGILLESS variable (`my $x := p`,
                        // where `p` is a `\p` parameter or a `my \p` alias) parses as
                        // a bare `BareWord` RHS, so it never reached the
                        // `compile_call_arg` route that emits `WrapVarRef` — unlike
                        // the sigiled `my $x := $p`. Without that tag the bind has no
                        // source identity at all: `SetLocal`'s bind path saw a plain
                        // value with `bind_source == None` and marked the target
                        // immutable, so `my $x := p; $x = 1` died with "Cannot assign
                        // to an immutable value" even though `p` aliases a writable
                        // caller container. Restricted to names the compiler knows
                        // are sigilless variables, of this frame or of one around
                        // it, so an ordinary bareword (a type
                        // name, a constant, a listop call) is untouched.
                        || matches!(expr, Expr::BareWord(n) if self.names_sigilless_binding(n)))
                {
                    // A scalar `:=` bind to a *whole* container variable
                    // (`my $ref := @a` / `my $ref := %h`) must alias the same
                    // container, not snapshot it (so `$ref.push` mutates `@a`).
                    // Likewise a bind to an inline declaration (`my $a := my $b`,
                    // which the parser leaves as a bare `VarDecl` with the
                    // `__scalar_bind` trait rather than wrapping it in the
                    // bound SyntheticBlock that `my $a := $b` gets) must alias
                    // the freshly-declared variable's container.
                    // Route through compile_call_arg so WrapVarRef is emitted and
                    // SetLocal's bind path shares one cell. (Scalar binds normally
                    // take the assignment path below, which only Arc-shares — a
                    // COW push would then detach the alias.)
                    self.scalar_bind_autovivify = true;
                    self.bind_terminal = true;
                    self.bind_target_direct = true;
                    self.compile_call_arg(expr);
                    if item_source.is_some() {
                        self.code.emit(OpCode::ItemizeContainer);
                    }
                    self.scalar_bind_autovivify = false;
                    self.bind_terminal = false;
                } else {
                    // An uninitialized `&`-sigil variable (`my &foo;` / `my &;`)
                    // defaults to the `Callable` type object, not Any/Nil.
                    let callable_default = Expr::BareWord("Callable".to_string());
                    // An uninitialized untyped `$` scalar (`my $x;`) holds the
                    // Any type object, not Nil (PLAN 8.5 step 3) — see
                    // `uninit_untyped_scalar_defaults_to_any`.
                    let any_default = Self::any_type_object_expr();
                    let native_default = (!name.starts_with('@')
                        && !name.starts_with('%')
                        && !name.starts_with('&')
                        && !has_explicit_initializer
                        && Self::is_synthesized_decl_default(expr))
                    .then(|| {
                        type_constraint
                            .as_deref()
                            .and_then(|tc| self.native_default_expr_for_constraint(tc))
                    })
                    .flatten();
                    // `my Int &f;` / `my Callable[Int] $x;` hold the `Callable[Int]` type
                    // object, which keeps its parameter for `.of` (#16449).
                    let parametric_callable_default = (!name.starts_with(['@', '%'])
                        && !has_explicit_initializer
                        && matches!(expr, Expr::Literal(lit) if lit.is_nil()))
                    .then(|| {
                        type_constraint
                            .as_deref()
                            .filter(|tc| tc.starts_with("Callable[") && !tc.ends_with(":D"))
                    })
                    .flatten()
                    .map(|tc| {
                        Expr::Literal(crate::ast::Literal::package(crate::symbol::Symbol::intern(
                            tc,
                        )))
                    });
                    let rhs_expr = if let Some(default) = parametric_callable_default.as_ref() {
                        default
                    } else if has_default_trait
                        && !name.starts_with('@')
                        && !name.starts_with('%')
                        && matches!(expr, Expr::Literal(lit) if lit.is_nil())
                    {
                        // A computed default is evaluated once, by the trait,
                        // which replaces the `Nil` stored here (#23939). A `&`
                        // variable does not hold a `Nil` the trait could find.
                        default_trait_expr
                            .filter(|default| {
                                matches!(default, Expr::Literal(_)) || name.starts_with('&')
                            })
                            .unwrap_or(expr)
                    } else if name.starts_with('&')
                        && !has_explicit_initializer
                        && !scalar_bind_decont
                        && type_constraint.is_none()
                        && matches!(expr, Expr::Literal(lit) if lit.is_nil())
                    {
                        // `my Int &a` carries `Int` as a *return*-type constraint,
                        // not a value type; substituting a Callable default there
                        // would trip the value type-check. Only default to Callable
                        // for the unconstrained `my &a` / `my &`.
                        &callable_default
                    } else if Self::uninit_untyped_scalar_defaults_to_any(
                        name,
                        expr,
                        type_constraint.as_deref(),
                        custom_traits,
                        *bind,
                        *has_initializer,
                    ) {
                        &any_default
                    } else if let Some(native_default) = native_default.as_ref() {
                        native_default
                    } else {
                        expr
                    };
                    let list_element = name
                        .starts_with('&')
                        .then(|| Self::destructured_element_or_nil(rhs_expr))
                        .flatten();
                    let rhs_expr = list_element.as_ref().unwrap_or(rhs_expr);
                    self.compile_assignment_rhs_for_target(name, rhs_expr);
                    // `my $ref := $obj.attr`: flag the trailing accessor
                    // dispatch to return the attribute slot's ContainerRef cell
                    // (see MarkAccessorRefContext). Done HERE, on the normal
                    // assignment-RHS route, rather than by re-routing MethodCall
                    // RHS through compile_call_arg — that route compiles closure
                    // args as NON-escaping (the #2746 guard), which would unbox
                    // the captured outer writes of e.g. `my $v := lazy { $x++ }`
                    // (statement prefixes like `lazy`/`do` parse as MethodCall).
                    if scalar_bind_decont
                        && matches!(
                            rhs_expr,
                            Expr::MethodCall { .. } | Expr::DynamicMethodCall { .. }
                        )
                    {
                        self.mark_trailing_method_call_as_accessor_ref();
                    }
                }
                if let Some(start_idx) = constant_init_phaser_start {
                    self.code.emit(OpCode::CheckPhaserEnd);
                    let end_ip = self.code.ops.len() as u32;
                    if let OpCode::CheckPhaserStart {
                        end_ip: ref mut e, ..
                    } = self.code.ops[start_idx]
                    {
                        *e = end_ip;
                    }
                }
                // `constant @x = ...` should store a List, not an Array.
                // Coerce the value on the stack before storing.
                if name.starts_with('@') && constant.is_some() {
                    self.code.emit(OpCode::CoerceToList);
                }
                // Skip TypeCheck for hash declarations: the type constraint
                // applies to element values, not to the collection itself.
                // TODO: enforce per-element type constraints at assignment time.
                let is_hash = name.starts_with('%');
                let is_native_type = type_constraint
                    .as_ref()
                    .is_some_and(|tc| self.is_native_type_constraint(tc));
                // A `:=` bind of an array (`my Int @a := @src`) takes the bound
                // container whole: its element type is checked against the
                // declared one by the store (`check_array_bind_value_type`),
                // and the element-wise check here would test the Array itself
                // against `Int`.
                let is_array_bind = bind_vardecl && name.starts_with('@');
                // Without an initializer the value is the default itself. A
                // literal one that does not fit is reported by the trait loop
                // below, as `X::Parameter::Default::TypeCheck`.
                let mut deferred_bind_type_check = None;
                if let Some(tc) = type_constraint
                    && !is_hash
                    && !is_array_bind
                    && !marks.begin_static_definite
                    && !(!has_explicit_initializer
                        && !tc.contains('(')
                        && matches!(expr, Expr::Literal(_))
                        && matches!(default_trait_expr, Some(Expr::Literal(_))))
                    && !(has_explicit_initializer
                        && matches!(expr, Expr::Literal(lit) if lit.is_nil())
                        && !is_native_type)
                {
                    let tc_idx = self.checked_type_constant(tc);
                    // Build the display name for error messages (e.g. "a" -> "$a")
                    let display_name = if name.starts_with('@')
                        || name.starts_with('%')
                        || name.starts_with('&')
                    {
                        name.clone()
                    } else {
                        format!("${}", name)
                    };
                    let var_name_idx = self.code.add_constant(Value::str(display_name));
                    // A `:=` bind to a typed scalar reports X::TypeCheck::Binding
                    // on mismatch (e.g. `my Str $x := 3`), not Assignment. So
                    // does a typed sigilless declaration, which binds its
                    // initializer whether it is spelled `=` or `:=`
                    // (`my UInt \x = $o`); its right-hand side reaches the
                    // check wrapped in a VarRef, which only the bind check
                    // looks through. A sigilless name in a list declaration
                    // (`my (\b where "x") = ...`) is assigned, not bound.
                    if marks.pointy_param {
                        self.code
                            .emit(OpCode::TypeCheckParam(tc_idx, Some(var_name_idx)));
                    } else if marks.sigilless_decl {
                        self.code
                            .emit(OpCode::TypeCheckBind(tc_idx, Some(var_name_idx)));
                    } else if scalar_bind_decont && !name.starts_with('@') && !name.starts_with('%')
                    {
                        if *is_state {
                            self.code
                                .emit(OpCode::TypeCheckBind(tc_idx, Some(var_name_idx)));
                        } else {
                            // MarkVarDeclContext clears the checked mark. Emit
                            // the bind check after that mark so the store can
                            // reuse its result, including a side-effecting
                            // `where` predicate.
                            deferred_bind_type_check = Some((tc_idx, var_name_idx));
                        }
                    } else {
                        self.code.emit(OpCode::TypeCheck(
                            tc_idx,
                            Some(var_name_idx),
                            has_explicit_initializer,
                            // `my Int $x is default(3) = f()`: a `Nil` is no
                            // value to check, the trait applied after the
                            // store replaces it with the default (#23282).
                            has_default_trait,
                        ));
                    }
                }
                let sigil_role = match name.as_bytes().first() {
                    Some(b'&') => Some("Callable"),
                    Some(b'@') => Some("@"),
                    Some(b'%') => Some("%"),
                    _ => None,
                };
                if type_constraint.is_none()
                    && marks.pointy_param
                    && let Some(role) = sigil_role
                {
                    let tc_idx = self.code.add_constant(Value::str(role.to_string()));
                    let var_name_idx = self.code.add_constant(Value::str(name.clone()));
                    self.code
                        .emit(OpCode::TypeCheckParam(tc_idx, Some(var_name_idx)));
                } else if type_constraint.is_none()
                    && !marks.begin_static_definite
                    && (has_explicit_initializer
                        || scalar_bind_decont
                        || !Self::is_synthesized_decl_default(expr))
                {
                    let store = if constant.is_some() {
                        CodeVarStore::Constant
                    } else if scalar_bind_decont || bind_vardecl {
                        CodeVarStore::Bind
                    } else {
                        CodeVarStore::Assign
                    };
                    self.emit_code_var_check(name, expr, store);
                }
                self.decl_in_flight = None;
                let slot = match early_slot {
                    Some(slot) => slot,
                    None if *is_state => self.declare_state_local(name, marks),
                    None => self.declare_marked_local(name, marks),
                };
                self.record_scalar_decl_readonly(name, readonly_scalar_bind);
                self.record_scalar_decl_writable(name, is_plain_my && !is_scalar_colon_bind);
                // What an integer atomic on this scalar needs to know about its
                // declaration (#11834). A `:=` bind takes the bound container,
                // so its type is whatever that container's is: leave it unrecorded
                // for the run-time check to answer.
                if !bind_vardecl && *bind != Some(crate::ast::bind_decl::BindKind::Scalar) {
                    self.record_scalar_decl_type(name, type_constraint.as_deref());
                }
                if !*is_state
                    && !*is_our
                    && !is_constant_decl
                    && let OpCode::SetVarDynamic { local_slot, .. } =
                        &mut self.code.ops[set_var_dynamic_idx]
                {
                    *local_slot = Some(slot);
                }
                if !is_scalar_colon_bind && is_plain_my {
                    self.code.assigned_decl_slots.push(slot);
                }
                if is_scalar_colon_bind {
                    let sym = Symbol::intern(name);
                    if !self.code.scalar_bind_locals.contains(&sym) {
                        self.code.scalar_bind_locals.push(sym);
                    }
                    // A `:=` bind installs the RHS without a Scalar container, so
                    // `for $x` iterates the bound value's elements. The one
                    // exception is a bind to a plain itemized scalar
                    // (`my $x := $itemized`), which inherits the item container;
                    // a bind to another already-non-itemized bound scalar stays
                    // non-itemized. Classify the RHS to distinguish these.
                    let rhs_is_itemized_scalar = match expr {
                        Expr::Var(rhs) => self.scalar_var_is_bound_item(rhs),
                        Expr::Grouped(inner) => match inner.as_ref() {
                            Expr::Var(rhs) => self.scalar_var_is_bound_item(rhs),
                            _ => false,
                        },
                        // A pointy parameter holds the topic as one item.
                        Expr::Itemize(_) => true,
                        _ => false,
                    };
                    if !rhs_is_itemized_scalar {
                        self.noncontainer_bound_vars.insert(name.clone());
                    } else {
                        self.noncontainer_bound_vars.remove(name);
                    }
                }
                let mut late_publish = None;
                if *is_state {
                    // `state $n = f()` copies what the `is rw` `f` answers.
                    if !scalar_bind_decont
                        && !bind_vardecl
                        && *has_initializer
                        && marks.term == TermMark::No
                        && !name.starts_with(['@', '%', '&'])
                        && matches!(
                            expr.peel_parens(),
                            Expr::Call { .. } | Expr::CallOn { .. } | Expr::MethodCall { .. }
                        )
                    {
                        self.code.emit(OpCode::DerefResult);
                    }
                    if scalar_bind_decont
                        && marks.term == TermMark::No
                        && let Some(tc) = type_constraint
                    {
                        self.rebindable_typed_params
                            .insert(name.clone(), (tc.clone(), Some(slot)));
                    }
                    if let Some((guard_idx, key_sym)) = state_guard_idx {
                        if preapply_container_default {
                            self.emit_state_store_into_defaulted(slot);
                        }
                        self.emit_state_shape_mark(
                            name,
                            marks.shaped || !*has_initializer,
                            has_default_trait,
                        );
                        // Patch the guard jump target to the StateVarInit instruction
                        let state_init_ip = self.code.ops.len();
                        self.code.ops[guard_idx] =
                            OpCode::StateVarInitGuard(key_sym, state_init_ip as u32);
                        self.code.state_locals.push((slot as usize, key_sym));
                        self.code.emit(OpCode::StateVarInit(slot, key_sym));
                    } else {
                        // No guard (e.g., chained state declarations) — use the
                        // original approach where RHS is always evaluated.
                        if preapply_container_default {
                            self.emit_state_store_into_defaulted(slot);
                        }
                        self.emit_state_shape_mark(
                            name,
                            marks.shaped || !*has_initializer,
                            has_default_trait,
                        );
                        let key_sym = self.state_var_key(name, marks, self.code.ops.len());
                        self.code.state_locals.push((slot as usize, key_sym));
                        self.code.emit(OpCode::StateVarInit(slot, key_sym));
                    }
                } else {
                    let is_constant = constant.is_some();
                    // A plain scalar `our $x = <expr>` (no `:=` bind, no native
                    // type, no container sigil, no `constant`, no trait besides
                    // the internal "has an initializer" marker): install ONE
                    // shared `ContainerRef` cell under the lexical local slot
                    // AND the package-qualified name instead of the
                    // two-independent-stores sequence below. `our $x` and
                    // `$Pkg::x` (`$GLOBAL::x` at file scope) then name the SAME
                    // container — see `OpCode::DeclareOurScalar` and
                    // `docs/adr/README.md`-style rationale in
                    // news/2026-08/our-var-shared-cell.md. A declared type
                    // constraint rides on that cell, so it is enforced whichever
                    // name the variable is reached through (`$Pkg::x = "a"`).
                    // A native type (`our int $x`) keeps the old sequence: its
                    // store is a slot-typed one, not a Scalar-cell check. Every
                    // other `our` shape keeps the old two-store sequence below
                    // unchanged.
                    let use_our_cell = *is_our
                        && !shadows_outer_constant
                        && !is_constant
                        && !is_scalar_colon_bind
                        && !bind_vardecl
                        && !is_native_type
                        && !name.starts_with('@')
                        && !name.starts_with('%')
                        // An `our &code` shares one cell with its qualified name
                        // only for a plain `our &name = ...`; an operator-named
                        // or bodiless declaration keeps the two-store sequence.
                        && (!name.starts_with('&')
                            || ((has_explicit_initializer || is_our_bare_decl) && !name.contains(':')))
                        && !binds_term
                        && !scalar_bind_decont
                        // `is default` puts its value into that cell.
                        && custom_traits.iter().all(|(t, _)| t == "default")
                        && marks.is_plain();
                    // A typed `our @a` / `our %h` publishes the typed container
                    // `SetLocal` just built, not a second copy of the raw
                    // initializer: the global store would coerce that copy to a
                    // plain `Array`/`Hash`, and the package-qualified name
                    // (`@Pkg::a`, `%Pkg::h`) would lose its `Array[Int]`/`Hash[Int]`
                    // identity and with it the element constraint.
                    let our_typed_aggregate =
                        *is_our && type_constraint.is_some() && name.starts_with(['@', '%']);
                    // `our @a is default(5)`: the trait below gives the container its
                    // default, and the package gets that container after it.
                    let publish_after_traits = *is_our
                        && has_default_trait
                        && !preapply_container_default
                        && !is_constant
                        && !bind_vardecl
                        && name.starts_with(['@', '%']);
                    if use_our_cell {
                        let qualified = self.qualify_our_storage_name(spelled, name);
                        self.code
                            .our_locals
                            .push((slot as usize, qualified.clone()));
                        let qualified_idx = self.code.add_constant(Value::str(qualified));
                        let constraint_idx = type_constraint
                            .as_ref()
                            .map(|tc| self.code.add_constant(Value::str(tc.clone())));
                        self.code.emit(OpCode::DeclareOurScalar {
                            slot,
                            qualified_idx,
                            constraint_idx,
                        });
                    } else {
                        // For `our` we need a second copy of the value to store into the
                        // global. Normally we `Dup` the raw initializer up front, but for
                        // a constant the global store (`SetGlobalRaw`) coerces the value
                        // (e.g. calling `.Map` on a `%`-sigil RHS) — coercing the raw
                        // value a second time would invoke that side-effecting coercion
                        // twice. Instead, for constants we re-read the already-coerced
                        // value from the local slot via `GetLocal` after `SetLocal`.
                        // A defaulted `our @a` re-reads its local after the store
                        // instead (below): the global must hold the container the
                        // default-aware store filled, not a second copy of the raw
                        // initializer list.
                        let our_dup = *is_our
                            && !is_constant
                            && !preapply_container_default
                            && !publish_after_traits
                            && !our_typed_aggregate;
                        let redeclared = (our_dup
                            && name.starts_with(['@', '%'])
                            && type_constraint.is_none()
                            && !is_native_type
                            && !bind_vardecl
                            && !is_bound_container_vardecl
                            && custom_traits.is_empty()
                            && marks.is_plain())
                        .then(|| {
                            self.emit_redeclare_our_container(
                                slot,
                                self.qualify_our_storage_name(spelled, name),
                                !is_our_bare_decl,
                            )
                        });
                        if our_dup && name.starts_with(['@', '%']) {
                            // A lazy initializer is flagged once, so the local
                            // slot and the package store share one lazy list.
                            let idx = self.code.add_constant(Value::str(name.clone()));
                            self.code.emit(OpCode::ShareLazyArrayInit { name_idx: idx });
                        }
                        // Below the package store's copy, so `SetGlobalRaw`
                        // consumes that one and the raw value waits for its trait.
                        if stash_raw_init {
                            let trait_name_idx = self.type_named_trait_const(custom_traits);
                            self.code.emit(OpCode::StashVarDeclInit {
                                keep_raw: true,
                                hash: name.starts_with('%'),
                                trait_name_idx,
                            });
                        }
                        // A sigilless bind (`my \x := EXPR`) settles its
                        // writability from what the RHS actually DENOTES, and
                        // that is on the stack right here. Reading it back off
                        // the destination slot after the store cannot tell an
                        // aliased container apart from a slot that was boxed
                        // into a cell for an unrelated reason -- see
                        // `OpCode::MarkSigillessBind`. Its verdict waits on the
                        // stack, below the package store's copy, for the
                        // `MarkSigillessBind` `end_term_decl` emits.
                        if sigilless_bind_vardecl {
                            self.code.emit(OpCode::MarkSigillessBindSource);
                            self.sigilless_bind_verdicts += 1;
                        }
                        // `my $_` is a variable as any other: it holds a list
                        // as one item, where the topic aliases its source.
                        if name == "_" && !bind_vardecl && !is_constant {
                            self.code.emit(OpCode::Itemize);
                        }
                        if our_dup {
                            self.code.emit(OpCode::Dup);
                        }
                        if bind_vardecl {
                            self.code.emit(OpCode::MarkBindContext);
                        }
                        // Mark constant context so SetLocal uses List coercion for @ and
                        // skips Hash coercion for %, matching Raku's constant semantics.
                        // Scalar constants and sigilless declarations (`my \x = ...`)
                        // also carry the mark: both bind the value itself (no Scalar
                        // container), so SetLocal must not itemize it.
                        // (Not the term of a pattern's `:my \x = ...`, declared
                        // ahead of the match without a value.)
                        if is_constant || binds_term && *has_initializer {
                            self.code.emit(OpCode::MarkConstantContext);
                        }
                        // A default-trait decl suppresses the explicit-initializer
                        // mark: its `is default(...)` is applied AFTER the store, so
                        // SetLocal's untyped-Nil-to-Any reset would fire before the
                        // default is registered and clobber a runtime-Nil value
                        // (`my $foo is default(Nil) = do without ... { $_ }` must
                        // keep Nil — S04-statements/with.t 49/56). The store keeps
                        // Nil verbatim and the ApplyVarTrait that follows replaces a
                        // still-Nil scalar with its default.
                        if has_explicit_initializer
                            && (!has_default_trait || preapply_container_default)
                        {
                            self.code.emit(OpCode::MarkExplicitInitializerContext);
                        }
                        // Mark this SetLocal as coming from a VarDecl so the VM
                        // can allow overwriting immutable containers (e.g. Blob)
                        // when the local slot is reused across loop iterations.
                        if !preapply_container_default {
                            self.code.emit(OpCode::MarkVarDeclContext);
                        }
                        if let Some((tc_idx, var_name_idx)) = deferred_bind_type_check {
                            self.code
                                .emit(OpCode::TypeCheckBind(tc_idx, Some(var_name_idx)));
                        }
                        // A shaped declaration (`my @a[5] = ...`) keeps its declared
                        // shape; mark it so SetLocal does not strip the shape the way
                        // an unshaped value-copy (`my @u = @shaped`) does.
                        if marks.shaped {
                            self.code.emit(OpCode::MarkShapedDeclContext);
                        }
                        if Self::declares_quant_hash(name, custom_traits) {
                            self.code.emit(OpCode::MarkBindContext);
                        }
                        if scalar_bind_decont {
                            self.code.emit(OpCode::MarkScalarBindContext);
                        }
                        self.code.emit(OpCode::SetLocal(slot));
                        if scalar_bind_decont
                            && marks.term == TermMark::No
                            && let Some(tc) = type_constraint
                        {
                            self.rebindable_typed_params
                                .insert(name.clone(), (tc.clone(), Some(slot)));
                        }
                        // Of the constants several scopes of one package declare,
                        // only an exported one gets here as an `our`
                        // (`repeated_constants`). It keeps out of the package's
                        // store, where it would clobber the outer one. Any other
                        // constant that hides an outer one is another package's.
                        if *is_our
                            && (scalar_bind_decont || is_bound_container_vardecl)
                            && self.qualify_our_storage_name(spelled, name) == *name
                        {
                            // A file-scope `our $x := EXPR`, or `our @x`, rebinds the short
                            // name; the package's own container stays unbound,
                            // as in rakudo. The two spell the same store key
                            // here, so a second store would assign through the
                            // binding just made (#23620).
                            debug_assert!(our_dup);
                            self.code.emit(OpCode::Pop);
                        } else if *is_our
                            && our_dup
                            && marks.term != TermMark::No
                            && self.package_symbol_is_a_type(spelled)
                        {
                            // `our \x = 1; class x { }`: the package's symbol `x`
                            // is the type.
                            self.code.emit(OpCode::Pop);
                        } else if *is_our && !(shadows_outer_constant && *is_export) {
                            let qualified = self.qualify_our_storage_name(spelled, name);
                            // Track this slot as `our`-scoped so BlockScope restoration
                            // can sync the local from its global after block exit.
                            self.code
                                .our_locals
                                .push((slot as usize, qualified.clone()));
                            let idx = self.code.add_constant(Value::str(qualified));
                            if publish_after_traits {
                                late_publish = Some((slot, idx));
                            }
                            // Constants should not have their values coerced by the
                            // @/% container rules: `constant @x` stores a List,
                            // `constant %x` stores a Map (not Array/Hash).
                            if is_constant
                                || preapply_container_default
                                || our_typed_aggregate
                                || publish_after_traits
                            {
                                // Re-read the value `SetLocal` already coerced (and
                                // cached in the slot) so `SetGlobalRaw` does not run
                                // the coercion — and its side effects — a second time.
                                // A defaulted `our @a` publishes that same
                                // default-aware container for the same reason.
                                self.code.emit(OpCode::GetLocal(slot));
                                self.emit_publish_by_name(idx, is_constant);
                            } else {
                                // A `:=` bind of an `our` container var (`our %g := %h`)
                                // marks the var readonly as the bind signal; re-mark the
                                // bind context so the global store skips the readonly
                                // check (the mark is a bind signal, not a real RO).
                                // A scalar `:=` bind (`our $k := cglobal(...)`) re-marks
                                // it as well: the global store must install the bound
                                // `Proxy` itself, not FETCH it and STORE the value back.
                                if is_bound_container_vardecl || scalar_bind_decont {
                                    self.code.emit(OpCode::MarkBindContext);
                                }
                                self.emit_our_store(idx);
                            }
                        }
                        if let Some(jump) = redeclared.flatten() {
                            self.code.patch_jump(jump);
                        }
                    }
                }
                if *is_our
                    && !*is_export
                    && crate::compile_shared::export_stash_tag(&self.current_package).is_some()
                {
                    let name_idx = self.code.add_constant(Value::str(spelled.clone()));
                    self.code.emit(OpCode::PublishExportStashVar { name_idx });
                }
                if *is_export {
                    let tags_idx = if export_tags.is_empty() {
                        None
                    } else {
                        let entries = export_tags
                            .iter()
                            .cloned()
                            .map(Value::str)
                            .collect::<Vec<Value>>();
                        Some(self.code.add_constant(Value::array(entries)))
                    };
                    // The export is recorded under the declaration's storage
                    // key: a sigil-less constant's term key (#9962) is what
                    // tells the importer it is a term and not a sigil-stripped
                    // `$`-scalar export (`our $x is export` records `x`).
                    let scalar = !spelled.starts_with(['@', '%', '&', '\\'])
                        && !declares_term
                        && !crate::term_names::is_term_constant_decl(spelled, *constant);
                    self.code.emit(OpCode::RegisterVarExport {
                        name_idx,
                        tags_idx,
                        scalar,
                    });
                }
                // The trait that takes the raw initializer the store left below.
                let mut raw_init_pending = stash_raw_init;
                for (trait_name, trait_arg) in custom_traits {
                    // Skip internal markers (not real traits).
                    if trait_name.starts_with("__") {
                        continue;
                    }
                    if trait_name == "default" && preapply_container_default {
                        continue;
                    }
                    if let Some(arg) = trait_arg {
                        self.compile_var_trait_arg(arg);
                    }
                    let trait_name_idx = self.code.add_constant(Value::str(trait_name.clone()));
                    self.code.poison_declared_constraint(name);
                    let raw_init = raw_init_pending && Self::is_type_named_trait(trait_name);
                    raw_init_pending &= !raw_init;
                    self.code.emit(OpCode::ApplyVarTrait {
                        name_idx,
                        trait_name_idx,
                        has_arg: trait_arg.is_some(),
                        slot: self.local_map.get(name.as_str()).copied(),
                        raw_init,
                        scope: if is_our_bare_decl {
                            crate::opcode::VarDeclScope::OurBare
                        } else {
                            crate::opcode::VarDeclScope::of(*is_our, *is_state)
                        },
                    });
                }
                // Deferred type constraint registration after traits are applied
                if defer_type_constraint && let Some(tc) = type_constraint {
                    let tc_idx = self.code.add_constant(Value::str(tc.clone()));
                    self.emit_set_var_type(name, name_idx, tc_idx, *is_our);
                }
                if let Some((slot, idx)) = late_publish {
                    self.code.emit(OpCode::GetLocal(slot));
                    self.emit_publish_by_name(idx, false);
                }
                // Mark constant variables as readonly so that subsequent
                // assignments are rejected at runtime. WHICH exception that
                // assignment throws depends on whether the constant is a
                // sigiled *variable* or a bare *term*: rakudo reports
                // `constant $PI = 3.14; $PI = 5` as X::AdHoc ("Cannot assign
                // to an immutable value") because the lvalue is a variable
                // with no container, but `constant PI = 3.14; PI = 5` as
                // X::Assignment::RO ("Cannot modify an immutable Rat (3.14)")
                // because the lvalue is the value itself. mutsu's AST strips
                // the `$` from a scalar constant name, so the source sigil is
                // recovered from the declaration's `constant` field set by the
                // parser (`@`/`%` constants behave like the value form too).
                if is_constant_decl {
                    let kind = if *constant == Some(crate::ast::ConstantSigil::Scalar) {
                        crate::ast::ReadonlyKind::Immutable
                    } else {
                        crate::ast::ReadonlyKind::ImmutableValue
                    };
                    // A variable the constant hides has the same name.
                    let slot = constant
                        .filter(|sigil| !sigil.as_str().is_empty())
                        .and_then(|_| self.local_map.get(name.as_str()).copied());
                    self.code
                        .emit(OpCode::MarkVarReadonly(name_idx, kind, slot));
                }
            }
            Stmt::Assign {
                name,
                expr,
                op: op @ (AssignOp::Assign | AssignOp::Bind),
                target_is_sigilless,
            } if name != "*PID" => {
                if matches!(op, AssignOp::Bind) {
                    self.note_native_view(name, *target_is_sigilless, Some(expr));
                }
                // ADR-0061: inside a routine whose signature declares a `$self`
                // parameter, the reserved `$self` lexical key names that
                // parameter (which binds `"self"`).
                let name = &name.to_string();
                let cells = self.stored_source(name, matches!(op, AssignOp::Bind), expr);
                let expr = cells.as_ref().unwrap_or(expr);
                self.note_copied_list(name, matches!(op, AssignOp::Bind), expr);
                if matches!(op, AssignOp::Assign) && self.compile_scope_name_store(name, expr) {
                    self.code.emit(OpCode::Pop);
                    return;
                }
                // `$OUTER::x := $y` / `$OUTER::x = v` stores to the binding
                // `OUTER::` names (#10676, #10827): the plain `$x` when no
                // scope in between shadows it, else the key that binding's
                // shared cell is published under (see `outer_ref`).
                let outer_target;
                let name = match self.outer_write_target(name, matches!(op, AssignOp::Bind)) {
                    Some(target) => {
                        outer_target = target;
                        &outer_target
                    }
                    None => name,
                };
                // `b = 5` on an in-scope sigil-less constant targets the term,
                // stored under its term key (#9962), not a same-named `$b`. So
                // does one whose target this unit cannot see at all (`EVAL
                // 'b = 5'`); the VM falls back to the plain name when no term
                // of that spelling is in scope.
                let term_target = target_is_sigilless
                    .then(|| self.sigilless_assign_target_key(name))
                    .flatten();
                let name = term_target.as_ref().unwrap_or(name);
                // Keep `provably_bare_receiver_vars` (see its doc, and the
                // matching `Stmt::VarDecl` arm) live across a REASSIGNMENT
                // too, not just the declaration: a plain scalar `=`/`:=` and a
                // bare `@`-name `:=` rebind (`@a := (1,2,3);` with no `my`,
                // legal in raku — the earlier `my @a := ...`'s VarDecl has
                // already run) both change what the name denotes, and a stale
                // `true` surviving such a rebind to something NOT provably
                // bare would be a false positive (a spurious throw raku does
                // not have), the one direction this oracle must never take.
                let is_plain_scalar_reassign =
                    !name.starts_with('@') && !name.starts_with('%') && !name.starts_with('&');
                let is_bound_array_reassign = matches!(op, AssignOp::Bind) && name.starts_with('@');
                if is_plain_scalar_reassign || is_bound_array_reassign {
                    let bare = Self::value_expr_denotes_bare_receiver(expr);
                    // Skip the key allocation on the common `remove` path for a
                    // program that never populated the set at all — this arm
                    // fires for every plain scalar assignment, including inside
                    // hot loops (`$x = $x + 1`), so a `format!` on every one of
                    // them would be a real, broad cost for no behavior change.
                    if bare || !self.provably_bare_receiver_vars.is_empty() {
                        let key = if is_bound_array_reassign {
                            name.clone()
                        } else {
                            format!("${name}")
                        };
                        if bare {
                            self.provably_bare_receiver_vars.insert(key);
                        } else {
                            self.provably_bare_receiver_vars.remove(&key);
                        }
                    }
                }
                if matches!(op, AssignOp::Bind) && self.compile_stash_var_bind(name, expr) {
                    self.code.emit(OpCode::Pop);
                    return;
                }
                if matches!(op, AssignOp::Assign)
                    && let Some(store) =
                        super::pseudo_stash_store::dynamic_name_store(name, expr, false)
                {
                    self.compile_expr(&store);
                    self.code.emit(OpCode::Pop);
                    return;
                }
                // A plain object/scalar invocant is immutable, but an aggregate
                // invocant such as `@items` is a caller-owned container and
                // Raku lets a method replace it through `self`. Compile the
                // latter through an internal assignment target; the VM checks
                // whether the current implicit invocant arrived with a live
                // aggregate container and rejects every other shape. Outside
                // a method `self` is an ordinary user variable, so this branch
                // must remain method-scoped.
                if name == "self" && self.lexically_in_method {
                    self.with_escape(true, |c| c.compile_expr(expr));
                    let marker = self.code.add_constant(Value::str(
                        crate::env::IMPLICIT_SELF_ASSIGN_NAME.to_string(),
                    ));
                    self.code.emit(OpCode::AssignExpr(marker, false));
                    self.code.emit(OpCode::Pop);
                    return;
                }
                // `&foo = ...` on a routine name is read-only, but a `my &k`
                // declared in an enclosing frame is an ordinary Callable
                // container that a closure may assign through. So is one of
                // the unit pad a parse-time `BEGIN` reaches by name.
                if self.code_name_is_routine(name) {
                    // The right-hand side runs first, as on rakudo, and the
                    // free variables of a closure in it are the code's own
                    // (a parse-time `BEGIN`'s closed analysis reads them).
                    self.with_escape(true, |c| c.compile_expr(expr));
                    self.code.emit(OpCode::Pop);
                    self.code.emit(OpCode::AssignReadOnly);
                    return;
                }
                // For &!attr (callable private attributes), strip the &
                // sigil so the env key matches the attribute name (!attr).
                // A `:=` bind of `&!attr` keeps the attribute's `!attr` key.
                let effective_name = if name.starts_with("&!") && matches!(op, AssignOp::Bind) {
                    &name[1..]
                } else if let Some(own) = self.my_pad_store_name(name) {
                    own
                } else {
                    name.as_str()
                };
                // A genuine `$*x = ...` assignment to a never-declared dynamic var
                // throws X::Dynamic::NotFound, and so does `$*x := ...`. Param
                // binding and `my` decls use other paths.
                if matches!(op, AssignOp::Assign | AssignOp::Bind) {
                    self.maybe_emit_dynamic_var_check(effective_name);
                }
                // A source-preserving compound assignment still uses the
                // ordinary Stmt::Assign execution path. Feed its expanded
                // expression to the fused RMW and assignment helpers; the
                // marker is for RakuAST conversion and must not disable the
                // atomic scalar fast path.
                let execution_expr = match expr {
                    Expr::CompoundAssign { expanded, .. } => match expanded.as_ref() {
                        Expr::AssignExpr {
                            name: expanded_name,
                            expr,
                            ..
                        } if expanded_name == effective_name => expr.as_ref(),
                        // A marker can also be the RHS of an outer assignment,
                        // e.g. `@p = $a or= 3, 4`. In that case the inner
                        // assignment must execute as part of the RHS; only
                        // unwrap the assignment when it is this statement's
                        // own compound target.
                        expanded => expanded,
                    },
                    _ => expr,
                };
                // A read-modify-write words an immutable binding's refusal by
                // its value (#18986).
                let modifies = matches!(expr, Expr::CompoundAssign { expanded, .. }
                    if matches!(expanded.as_ref(), Expr::AssignExpr { name, .. } if name == effective_name));
                // Emit readonly check for assignment to potentially readonly params.
                // Skip the check for `:=` (rebinding replaces the container).
                let name_idx = self
                    .code
                    .add_constant(Value::str(effective_name.to_string()));
                // The anonymous state scalar (`$`, compiled as `__ANON_STATE#`)
                // can never be readonly via the sigilless-binding mechanism, and
                // SetGlobal performs its own readonly_vars check, so the extra
                // CheckReadOnly op (which allocates a `__mutsu_sigilless_readonly::`
                // lookup key on every assignment) is pure overhead here.
                let check_read_only =
                    !matches!(op, AssignOp::Bind) && effective_name != "__ANON_STATE#";
                if matches!(op, AssignOp::Bind) {
                    // `$a := ($z)` binds what `$a := $z` does (#23236).
                    let expr = if effective_name.starts_with(['@', '%', '&']) {
                        expr
                    } else {
                        Self::container_behind_item(expr).unwrap_or_else(|| expr.peel_parens())
                    };
                    // `$a := my $z = 2` binds `$a` to `$z`'s container.
                    // Evaluated as an expression the declaration yields only
                    // its value, so the rebind stored it into a fresh cell
                    // that a closure over `$a` never saw (#9308). Run the
                    // declaration first -- before the bind markers below,
                    // which its own store would otherwise consume -- and then
                    // bind the declared variable exactly as `$a := $z` does.
                    let mut deferred_bind_marks: Vec<OpCode> = Vec::new();
                    let defer_bind_marks = super::body_scans::expr_declares_bound_var(expr);
                    let decl_source = Self::scalar_decl_bind_source(effective_name, expr);
                    let declared = decl_source.map(|(decl, declared)| {
                        self.compile_stmt(decl);
                        Expr::Var(declared.to_string())
                    });
                    let expr = declared.as_ref().unwrap_or(expr);
                    let mut scalar_elem_bind = false;
                    if effective_name.starts_with('@') || effective_name.starts_with('%') {
                        // A container rebind (`@a := ...`, `%h := ...`) replaces
                        // the whole container: mark the bind so SetGlobal rebinds
                        // the slot instead of assigning *into* the current value
                        // (which for an immutable QuantHash would wrongly throw
                        // "Cannot modify an immutable Set").
                        if defer_bind_marks {
                            deferred_bind_marks.push(OpCode::MarkBindContext);
                        } else {
                            self.code.emit(OpCode::MarkBindContext);
                        }
                    } else if !effective_name.starts_with('&') {
                        // A scalar rebind (`$r := ...`) is still a bind: mark it
                        // so SetLocal records the bound-decont marker (it has no
                        // `__scalar_bind` trait like a `my $r := ...` VarDecl
                        // does). Without this the rebind is seen as a plain
                        // assignment and clears the marker, so `$r.VAR.^name`
                        // would wrongly report Scalar and `@a = $r` would itemize.
                        if defer_bind_marks {
                            deferred_bind_marks.push(OpCode::MarkScalarBindContext);
                        } else {
                            self.code.emit(OpCode::MarkScalarBindContext);
                        }
                        // A bound array/hash element (`$x := @a[1]`) must share a
                        // cell with the source slot so a later `$x = v` writes
                        // through to `@a[1]`, exactly like the `my $x := @a[1]`
                        // VarDecl path. Without cell promotion the rebind just
                        // snapshots the element value.
                        // A conditional over elements (`$t := $c ?? 1 !! $t<k>`)
                        // binds the selected branch's element the same way.
                        scalar_elem_bind = matches!(expr, Expr::Index { .. })
                            || self.is_container_choice(expr)
                            // `$t := do { ...; $s }`: the block's tail names
                            // the container (#23236).
                            || Self::is_bind_container_block(expr);
                    }
                    if effective_name == "_" {
                        self.note_topic_rebind();
                    }
                    // Signal rebind context for cleanup of old bind pairs.
                    if defer_bind_marks {
                        deferred_bind_marks.push(OpCode::MarkRebindContext {
                            topic: effective_name == "_",
                        });
                    } else {
                        self.code.emit(OpCode::MarkRebindContext {
                            topic: effective_name == "_",
                        });
                    }
                    if scalar_elem_bind {
                        self.scalar_bind_autovivify = true;
                        self.bind_terminal = true;
                        self.bind_target_direct = true;
                        // An element of a `List` that holds a bare value binds
                        // that value, as in a declaration.
                        let saved_raw = std::mem::replace(&mut self.raw_list_elem_terminal, true);
                        self.compile_call_arg(expr);
                        self.raw_list_elem_terminal = saved_raw;
                        self.scalar_bind_autovivify = false;
                        self.bind_terminal = false;
                    } else if Self::aggregate_bind_takes_item_value(effective_name, expr) {
                        // `@a := $x` binds the array `$x` holds, so a later
                        // assignment to `$x` leaves `@a` alone.
                        self.compile_expr(expr);
                    } else if let Expr::BareWord(word) = expr
                        && !self.bareword_denotes_variable(word)
                    {
                        // `$s := IB`: a bareword that names a type, package or
                        // term is a VALUE, not a variable, so there is no
                        // source container to alias. `compile_call_arg` would
                        // tag it with `WrapVarRef` (a shape tag meant for `is
                        // rw` call arguments), and `SetLocal` would then run
                        // the whole named-source alias path -- alias key,
                        // readonly probe, frame walk, env mirror -- on every
                        // execution for a name no variable has (#9651).
                        // Compile it the way a literal source (`$s := 1`) is:
                        // a plain value that the scalar-bind marks immutable.
                        self.compile_expr(expr);
                        self.code.emit(OpCode::ContainerizePair);
                    } else if let Expr::BareWord(src) = expr
                        && self
                            .for_param_names
                            .iter()
                            .any(|p| p.strip_prefix('\\') == Some(src.as_str()))
                        && !self.local_map.contains_key(src.as_str())
                    {
                        // A sigilless `for` parameter (`-> \p`) is the element's
                        // cell under its bare env name. A `VarRef` would make the
                        // bind re-resolve `p` through the sigilless alias table,
                        // so hand over the cell itself (#14789).
                        // The env key keeps the backslash (`\p`).
                        let src_idx = self.code.add_constant(Value::str(format!("\\{src}")));
                        self.code.emit(OpCode::GetCallTempRaw(src_idx));
                    } else if let Expr::Var(src) = expr
                        && src == "_"
                        && !self.local_map.contains_key(src.as_str())
                    {
                        // `$x := $_` binds the topic's container as it is now,
                        // not the name `$_`: a block's topic is rebound and
                        // restored around it, and the alias must keep what it
                        // was bound to (`if $v -> $_ { $x := $_ }` keeps the
                        // value after the block, #20061).
                        let src_idx = self.code.add_constant(Value::str(src.clone()));
                        self.code.emit(OpCode::GetCallTempRaw(src_idx));
                    } else if let Expr::Var(src) = expr
                        && self.for_param_names.contains(src)
                        && !self.local_map.contains_key(src.as_str())
                    {
                        // `$x := $p` of a `for` parameter that lives in env
                        // (no slot): the parameter aliases the element's own
                        // cell (ADR-0045), so bind that raw cell, not the value
                        // `GetGlobal` would read out of it (#14766).
                        let src_idx = self.code.add_constant(Value::str(src.clone()));
                        self.code.emit(OpCode::GetCallTempRaw(src_idx));
                        self.code
                            .emit(OpCode::wrap_var_ref(src_idx, crate::opcode::NOT_A_LOCAL));
                    } else {
                        // An attribute bind must seat the source's own cell
                        // in the instance. An ordinary lexical bind keeps its
                        // existing name-resolution path through shadowing
                        // callers and later source rebinds (ADR-0024).
                        if crate::value::attr_twigil_base(effective_name).is_some()
                            && let Expr::Var(src) = expr
                        {
                            self.register_container_ref_capture_if_free(src);
                        }
                        // `$x := $obj.attr` binds the attribute's container.
                        self.bind_target_direct = !effective_name.starts_with(['@', '%', '&'])
                            && matches!(
                                expr,
                                Expr::MethodCall { .. } | Expr::DynamicMethodCall { .. }
                            );
                        let source_start = self.code.ops.len();
                        self.compile_bind_source(expr);
                        // (No source spells a literal container:
                        // `Stmt::is_begin_bind_replay`.)
                        if matches!(expr, Expr::Literal(_) | Expr::Host(_))
                            && self.code.ops[source_start..].iter().any(|op| {
                                matches!(op, OpCode::LoadConst(source)
                                    if self.code.constants[*source as usize].is_container_ref())
                            })
                            && !effective_name.starts_with(['@', '%', '&'])
                            && !crate::qualified::is_qualified_str(effective_name)
                        {
                            let name_idx = self
                                .code
                                .add_constant(Value::str(effective_name.to_string()));
                            self.code.emit(OpCode::PublishReplayedOur(name_idx));
                        }
                    }
                    // The markers are consumed by the store below, so they are
                    // emitted AFTER the source: a declaration inside it
                    // (`$p := (my $q := $p).succ`) has its own bind markers
                    // and must not eat these.
                    for mark in deferred_bind_marks {
                        self.code.emit(mark);
                    }
                    self.emit_param_rebind_check(effective_name);
                } else {
                    if self.compile_call_result_store(effective_name, execution_expr) {
                        self.code.emit(OpCode::Pop);
                        return;
                    }
                    if modifies && self.unit_writes.bound.contains(effective_name) {
                        self.compile_expr(expr);
                        self.code.emit(OpCode::Pop);
                        return;
                    }
                    // Fuse `$local ~= rhs` into one instruction that reads the
                    // slot AFTER the RHS and appends in place (#8695). It
                    // performs its own store, so nothing is left to emit.
                    let check = check_read_only.then_some((name_idx, modifies));
                    if self.try_compile_fused_concat_assign_local(
                        effective_name,
                        execution_expr,
                        check,
                    ) {
                        return;
                    }
                    // Fuse `$x OP= rhs` (parsed as `$x = $x OP rhs`) into an
                    // atomic RMW for plain env-named scalars (Track C). The fused
                    // op leaves the result on the stack; statement context wants
                    // nothing, so discard it.
                    if self.try_compile_fused_compound_assign(effective_name, execution_expr, check)
                    {
                        self.code.emit(OpCode::Pop);
                        return;
                    }
                    self.compile_assignment_rhs_for_target(effective_name, execution_expr);
                    // After the RHS, as rakudo assigns: `$ro = f()` runs `f`
                    // before the assignment dies. Right before the store, so the
                    // `SIGILLESS_STORE` mark it may set is that store's.
                    let store_checks = matches!(op, AssignOp::Assign)
                        && *target_is_sigilless
                        && self.names_free_term(effective_name);
                    if check_read_only && !store_checks {
                        let check = self.read_only_check_op(name_idx, modifies);
                        self.code.emit(check);
                    }
                }
                // An assignment whose target is a sigilless binding (`-> \v`
                // loop-param bind stmts — `build_for_bind_stmts` strips the
                // `\` so the runtime cannot tell — or a write through a
                // sigilless alias) must NOT itemize the stored value: a
                // sigilless name is a non-container alias, so `\seed` bound
                // to a List stays a bare List (roast S03-sequence/exhaustive.t
                // drives `-> \description, \seed, ...` through these binds).
                // `v = rhs` to a source-level sigilless name stores INTO the
                // Array/Hash `v` is bound to (`Array.STORE`), so every other
                // holder of it sees the new contents.
                if matches!(op, AssignOp::Assign) && *target_is_sigilless {
                    let name = effective_name;
                    let slot = self.local_map.get(name).copied().unwrap_or(u32::MAX);
                    let name_idx = self
                        .code
                        .add_constant(Value::str(self.qualify_variable_name(name)));
                    self.code
                        .emit(OpCode::SigillessAggregateStore { name_idx, slot });
                }
                if matches!(op, AssignOp::Assign)
                    && crate::term_names::term_spelling(effective_name)
                        .is_some_and(|n| self.sigilless_locals.contains(n))
                {
                    self.code.emit(OpCode::MarkParamRawBindContext);
                }
                // A statement-level `$x := ...` rebind (no `my`, not
                // `$CALLER::...`) has no `TagContainerRef` of its own — it
                // goes straight to `SetLocal`/`SetGlobal` below — so record
                // its target slot here for `rebound_slots` (#9237).
                if matches!(op, AssignOp::Bind) {
                    let source_slot = self.local_map.get(effective_name).copied();
                    self.code.note_rebound_slot(source_slot);
                    if source_slot.is_none() {
                        self.code.note_rebound_name(effective_name);
                    }
                }
                let store = match op {
                    AssignOp::Bind => CodeVarStore::Bind,
                    _ => CodeVarStore::Assign,
                };
                self.emit_code_var_check(effective_name, execution_expr, store);
                self.emit_set_named_var(effective_name);
                if matches!(op, AssignOp::Bind) {
                    // An arm of a conditional ends in a jump to the store.
                    if !self.is_container_choice(expr) {
                        self.fuse_bind_local_scalar(effective_name);
                    }
                }
            }
            Stmt::If {
                cond,
                then_branch,
                else_branch,
                binding_var,
                is_statement_modifier,
                ..
            } => {
                // Check if the then_branch uses @_ (bare if blocks receive
                // the condition value as @_ in Raku).
                let needs_at_underscore = binding_var.is_none()
                    && !*is_statement_modifier
                    && self.branch_takes_own_args(cond, then_branch);
                // A bare `if EXPR { ... $^a ... }` whose block has a scalar
                // placeholder receives the condition value as that placeholder
                // (like `if EXPR -> $a { ... }`), so `if 42 { $^a.say }` prints 42.
                // The bind itself (and the arity failure when the branch declares
                // more placeholders than the single condition value satisfies) is
                // ADR-0048 D3's shared `emit_inlined_body_placeholder_binds`.
                //
                // An `if`/`unless`/`with`/`without` STATEMENT MODIFIER introduces
                // no block of its own (the oracle classifies it `Transparent`), so
                // its "body" placeholders are the enclosing routine's own
                // parameters: `sub f { say "$^a" if 1; 0 }; f(7)` must print 7, not
                // the condition. The two value-position `if` sites already carried
                // this guard; this one did not, which is why only the *non-tail*
                // statement-modifier form diverged.
                let bind_cond_placeholders = binding_var.is_none() && !*is_statement_modifier;
                let binds_cond_placeholder =
                    bind_cond_placeholders && Self::inlined_body_binds_supplied_value(then_branch);
                let needs_cond_value = needs_at_underscore || binds_cond_placeholder;
                // A condition that is a compile-time constant resolves the branch
                // here (ADR-0006 §2.2): `constant DEBUG = False; if DEBUG { note
                // ... }` emits nothing at all. The unreachable branch is only
                // dropped when it declares nothing (raku installs declarations
                // even in a never-taken branch) — otherwise the runtime branch is
                // compiled as usual.
                if binding_var.is_none()
                    && !needs_cond_value
                    && (*is_statement_modifier || !self.block_takes_own_args(else_branch))
                    && let Some(taken) = self.const_condition(cond)
                {
                    let (live, dead) = if taken {
                        (then_branch, else_branch)
                    } else {
                        (else_branch, then_branch)
                    };
                    if Self::branch_is_droppable(dead) {
                        self.compile_resolved_branch(live, *is_statement_modifier);
                        return;
                    }
                }
                // Everything below is position-independent and lives in
                // `control_if.rs`, shared with the expression form.
                self.compile_if_construct(
                    cond,
                    then_branch,
                    else_branch,
                    binding_var,
                    *is_statement_modifier,
                    crate::compiler::control_if::IfPosition::Statement,
                );
            }
            Stmt::While {
                cond,
                body,
                label,
                is_statement_modifier,
                is_until,
                is_bare_term: _,
            } => {
                let (pre_stmts, loop_body, post_stmts) = self.expand_loop_phasers(
                    body,
                    label.as_deref(),
                    false,
                    &[],
                    super::helpers_phasers::PhasedLoop::Conditional,
                );
                for s in &pre_stmts {
                    self.compile_stmt_of_sunk_block(s);
                }
                // When the loop body contains `$_ := expr` (topic rebind via `:=`), wrap
                // the body in a BlockScope so the rebind is lexically scoped per iteration.
                // BlockScope naturally prevents `$_` from propagating out.
                // Note: plain `$_ =` does NOT trigger wrapping — that would break `with`-block
                // topic restoration which relies on `body_mutates_topic` for isolation.
                // So does a body with a `my $x` while the condition names an
                // enclosing `$x` (#23440).
                // The block takes the condition value as its `@_`.
                let binds_args = !*is_statement_modifier
                    && !Self::inlined_body_binds_supplied_value(&loop_body)
                    && self.branch_takes_own_args(cond, &loop_body);
                let outer_args = binds_args.then(|| self.begin_own_args());
                let own_block = Self::body_rebinds_topic(&loop_body)
                    || !*is_statement_modifier
                        && super::body_scans::header_names_body_decl(&[Some(cond)], &loop_body);
                let routine_scope = self.open_routine_scope(&loop_body);
                let fresh_state =
                    !*is_statement_modifier || Self::loop_body_is_sole_block(&loop_body);
                let loop_idx = self.code.emit(OpCode::WhileLoop {
                    cond_end: 0,
                    body_end: 0,
                    label: label.clone(),
                    collect: false,
                    isolate_topic: false,
                    fresh_state,
                });
                // ADR-0048 D4: a `while`/`until` BLOCK is invoked with the
                // RAW condition value on every pass, so the bind lives in the
                // condition region (re-executed each iteration) rather than in
                // the body. `until COND` is parsed as `while !COND` but raku
                // supplies the written condition's value, so the supply
                // expression peels that synthetic `!` off
                // (`loop_supplied_condition`) and the negation is re-applied
                // to the copy the loop actually tests.
                //
                // A `while`/`until` STATEMENT MODIFIER introduces no block, so
                // its placeholders belong to the enclosing routine and nothing
                // is bound here (the oracle classifies it `Transparent`).
                let binds_cond_placeholder =
                    !*is_statement_modifier && Self::inlined_body_binds_supplied_value(&loop_body);
                if binds_cond_placeholder {
                    self.compile_condition_expr(Self::loop_supplied_condition(cond, *is_until));
                    self.code.emit(OpCode::Dup);
                    self.emit_inlined_body_placeholder_bind_value(&loop_body, ArgSupply::Condition);
                    if *is_until {
                        self.code.emit(OpCode::Not);
                    }
                } else if binds_args {
                    self.compile_condition_expr(Self::loop_supplied_condition(cond, *is_until));
                    self.code.emit(OpCode::Dup);
                    self.emit_block_args_bind(Self::loop_supplied_condition(cond, *is_until));
                    if *is_until {
                        self.code.emit(OpCode::Not);
                    }
                } else {
                    self.compile_tested_condition(cond);
                }
                self.code.patch_while_cond_end(loop_idx);
                let body_start = self.code.ops.len();
                if own_block {
                    self.compile_loop_body_block(&loop_body);
                } else {
                    // A sole `{ ... }` in a prefix `while`/`until` body is a
                    // NESTED bare block that re-clones per iteration, so its
                    // `state` restarts (raku: 1 1 1) — no ResetStateLocals
                    // suppression here.
                    //
                    // For ADR-0048 D3/D6 that sole block is the construct's
                    // own body ONLY in the `{ ... } while COND` MODIFIER form;
                    // a block genuinely nested in a prefix loop's braces
                    // (`while 42 { { $^a } }`) is a second, separately-invoked
                    // zero-argument Block, and raku raises "Too few
                    // positionals passed; expected 1 argument but got 0" for
                    // it. Phase 3 could not tell the two apart and
                    // conservatively suppressed both; `is_statement_modifier`
                    // (added for D4) now distinguishes them. Re-noted because
                    // `expand_loop_phasers` rebuilt the body list.
                    if *is_statement_modifier {
                        self.note_construct_body_block_stmts(&loop_body);
                    }
                    // The arity failure is raised when the block is INVOKED,
                    // so it belongs inside the body region: `while 0 { "$^a
                    // $^b" }` must not raise at all.
                    if !*is_statement_modifier {
                        self.emit_inlined_body_placeholder_arity_die(
                            &loop_body,
                            ArgSupply::Condition,
                        );
                    }
                    self.compile_scope_restored_loop_body(&loop_body, body, *is_statement_modifier);
                }
                self.code.patch_loop_end(loop_idx);
                self.close_routine_scope(routine_scope);
                if fresh_state {
                    self.scope_once_sites(body_start);
                }
                if let Some(outer) = outer_args {
                    self.end_own_args(outer);
                }
                for s in &post_stmts {
                    self.compile_stmt_of_sunk_block(s);
                }
            }
            Stmt::For {
                iterable,
                param,
                param_def,
                params,
                params_def,
                body,
                label,
                mode,
                rw_block,
                explicit_zero_params,
                is_statement_modifier,
                uses_block_magic,
            } => {
                // `for values %h { ... }` is the routine form of `for %h.values`
                // and aliases the same value containers (`clip-to 0, $_, 255 for
                // values %r` writes through). Normalize it to the method form so
                // it reuses the values-alias write-back path.
                if let Expr::Call { name, args, .. } = iterable
                    && name.as_str() == "values"
                    && args.len() == 1
                    && matches!(args[0], Expr::HashVar(_) | Expr::ArrayVar(_))
                    && !self.routine_name_taken(*name, "values")
                {
                    let mut rewritten = stmt.clone();
                    if let Stmt::For { iterable: it, .. } = &mut rewritten {
                        *it = Expr::MethodCall {
                            target: Box::new(args[0].clone()),
                            name: *name,
                            args: Vec::new(),
                            modifier: None,
                            quoted: false,
                            sugar: false,
                        };
                    }
                    self.unsunk_tail = self.stmt_unsunk;
                    self.compile_stmt(&rewritten);
                    return;
                }
                let parts = crate::compiler::control_for::ForParts {
                    iterable,
                    param,
                    param_def: param_def.as_ref(),
                    params,
                    params_def,
                    body,
                    label,
                    mode: *mode,
                    rw_block: *rw_block,
                    explicit_zero_params: *explicit_zero_params,
                    is_statement_modifier: *is_statement_modifier,
                    uses_block_magic: *uses_block_magic,
                    collect: false,
                };
                // `-> |c` / `-> $a, |c`: the capture is declared in the body
                // (#22777), the loop binds the positionals.
                if let Some(mut desugared) = crate::rakuast::for_capture::desugar(stmt) {
                    self.unsunk_tail = self.stmt_unsunk;
                    if self.loop_may_call_own_map(&parts) {
                        self.compile_for_or_own_map(parts, |c, parts| {
                            if let Stmt::For { iterable, .. } = &mut desugared {
                                *iterable = parts.iterable.clone();
                            }
                            c.compile_stmt(&desugared);
                        });
                    } else {
                        self.compile_stmt(&desugared);
                    }
                    return;
                }
                // Everything below is position-independent and lives in
                // `control_for.rs`, shared with the expression form.
                self.compile_for_construct(parts);
            }
            // ADR-0048 Phase 2: `loop {}` (headerless and C-style) does not
            // take a signature in raku. `repeat: true` (`repeat {}
            // while/until`) is deliberately EXCLUDED here — it is a
            // different, signature-capable construct (D4/Phase 4; see the
            // oracle's doc comment on `Stmt::Loop { repeat: true, .. }` in
            // `src/ast.rs`) — matching real `raku`, which does NOT reject a
            // placeholder in a `repeat` body
            // (`roast/S04-statements/repeat.t`'s "placeholders and 'repeat
            // while' mix" subtest). Guard placed before both real
            // `Stmt::Loop` arms (this one and the repeat-loop arm further
            // below), mirroring the existing `ClassDecl`/`RoleDecl` pattern.
            Stmt::Loop {
                body,
                repeat: false,
                ..
            } if self.emit_block_placeholder_die(body) => {}
            // C-style loop (non-repeat, no phasers)
            Stmt::Loop {
                init,
                cond,
                step,
                body,
                repeat,
                label,
                ..
            } if !*repeat => {
                let (pre_stmts, loop_body, post_stmts) = self.expand_loop_phasers(
                    body,
                    label.as_deref(),
                    false,
                    &[],
                    super::helpers_phasers::PhasedLoop::Conditional,
                );
                // Compile init statement (if any) before the loop opcode
                if let Some(init_stmt) = init {
                    self.compile_stmt(init_stmt);
                }
                for s in &pre_stmts {
                    self.compile_stmt_of_sunk_block(s);
                }
                // Layout: [CStyleLoop] [cond..] [body..] [step..]
                let routine_scope = self.open_routine_scope(&loop_body);
                let loop_idx = self.code.emit(OpCode::CStyleLoop {
                    cond_end: 0,
                    step_start: 0,
                    body_end: 0,
                    label: label.clone(),
                    collect: false,
                });
                // Compile condition (or push True if none)
                if let Some(cond_expr) = cond {
                    self.exempt_condition(cond_expr);
                    self.compile_tested_condition(cond_expr);
                } else {
                    self.code.emit(OpCode::LoadTrue);
                }
                self.code.patch_cstyle_cond_end(loop_idx);
                let body_start = self.code.ops.len();
                // Compile body. A sole `{ ... }` here is a nested bare block
                // (C-style `loop` has no statement-modifier form), so its
                // `state` restarts per iteration — no reset suppression.
                // A `$_ := ...` in the body is over at its end, as for `while`.
                if Self::body_rebinds_topic(&loop_body)
                    || super::body_scans::header_names_body_decl(
                        &[cond.as_ref(), step.as_ref()],
                        &loop_body,
                    )
                {
                    self.compile_loop_body_block(&loop_body);
                } else {
                    self.compile_scope_restored_loop_body(&loop_body, body, false);
                }
                self.code.patch_cstyle_step_start(loop_idx);
                self.scope_once_sites(body_start);
                // Compile step (if any)
                if let Some(step_expr) = step {
                    self.compile_expr(step_expr);
                    self.code.emit(OpCode::Pop);
                }
                self.code.patch_loop_end(loop_idx);
                self.close_routine_scope(routine_scope);
                for s in &post_stmts {
                    self.compile_stmt_of_sunk_block(s);
                }
            }
            Stmt::Call { name, args, .. } => {
                // Check for invocant colon syntax: foo($obj:) → $obj.foo()
                if let Some(method_call) = Self::invocant_colon_method_call(*name, args) {
                    self.compile_expr(&method_call);
                    // Sink context: a method-call statement (`foo($obj:);`,
                    // i.e. `$obj.foo();`) sinks its value, and sinking an
                    // unhandled Failure throws. `true` = the value is a fresh
                    // rvalue that may run a user-defined `sink` method.
                    if self.stmt_unsunk {
                        self.code.emit(OpCode::Pop);
                    } else {
                        self.code.emit(OpCode::SinkPop(true, true));
                    }
                    return;
                }

                let name = &self.fatal_call_name(*name);
                let name_str = name.resolve();

                // A `my &f` (or `&f`/`:&f` Callable parameter) binding visible
                // here SHADOWS a same-named builtin/registered sub for a
                // statement-position bare call too — the same shadowing
                // `compile_expr_call_inner` already applies at expression
                // position (`self.amp_binding_in_active_scope`). Without this,
                // the statement-call opcode then used here dispatched purely by
                // name at runtime, with no notion of a local Callable binding, so a
                // mid-body (non-final) statement call could reach a builtin or
                // control-flow implementation of the same name instead of the
                // lexical — e.g. `emit()`/`done()` followed by more statements,
                // with a lexical `&emit`/`&done` in scope, hit the real
                // supply/react control-flow builtins. Route it through the
                // expression-call path instead, which already resolves the
                // CodeVar. See
                // todo/tickets/code-lexical-does-not-shadow-a-builtin.md.
                // Qualified constants likewise need the expression path to
                // apply the term even when the result is sunk (#24254).
                if self.amp_binding_in_active_scope(&name_str) || self.calls_package_constant(*name)
                {
                    let call_expr = Expr::Call {
                        name: *name,
                        args: Self::call_args_to_expr_args(args),
                        listop: false,
                    };
                    self.compile_expr(&call_expr);
                    // Sink context: a bare call statement sinks its value (see
                    // the identical `SinkPop(false, true)` below for the
                    // normalized mutating-call path).
                    if self.stmt_unsunk {
                        self.code.emit(OpCode::Pop);
                    } else {
                        self.code.emit(OpCode::SinkPop(false, true));
                    }
                    return;
                }

                let rewritten_args = Self::rewrite_stmt_call_args(&name_str, args);
                let positional_only = rewritten_args
                    .iter()
                    .all(|arg| matches!(arg, CallArg::Positional(_)));

                // A slip argument does not stop the mutating-listop rewrite: it
                // round-trips to the expression form as `|EXPR`
                // (`Expr::Unary { op: Pipe }`), exactly what the expression
                // parser produces for the value-position spelling. Without this
                // `push(@a, 1, |@rest);` as a *statement* fell through to the
                // generic statement-call dispatch, which has no `push` routine
                // to resolve and died with "Unknown call: push" — while the same
                // call in value position (`my $r = push(...)`) worked. Limited to
                // the fixed listop set; an imported routine keeps the stricter
                // positional-only condition.
                let listop_slip_ok = matches!(
                    name_str.as_str(),
                    "push" | "unshift" | "append" | "prepend" | "splice"
                ) && rewritten_args
                    .iter()
                    .all(|a| matches!(a, CallArg::Positional(_) | CallArg::Slip(_)));

                // Normalize mutating/structural call statements through Expr::Call
                // so they reuse call rewrites and method-based mutation paths.
                if (positional_only || listop_slip_ok)
                    && Self::is_normalized_stmt_call_name(&name_str)
                {
                    let expr_args: Vec<Expr> = rewritten_args
                        .iter()
                        .filter_map(|arg| match arg {
                            CallArg::Positional(expr) => Some(expr.clone()),
                            CallArg::Slip(expr) => Some(Expr::Unary {
                                op: crate::token_kind::TokenKind::Pipe,
                                expr: Box::new(expr.clone()),
                                word: false,
                            }),
                            _ => None,
                        })
                        .collect();
                    let call_expr = Expr::Call {
                        name: *name,
                        args: expr_args,
                        listop: false,
                    };
                    self.compile_expr(&call_expr);
                    // Sink context: a bare call statement sinks its value, so a
                    // returned unhandled Failure throws (e.g. `pop @a;` /
                    // `shift @a;` on an empty array — Raku's X::Cannot::Empty).
                    // A function-call return is not auto-`sink`ed unless the
                    // callee hands back a decontainerized value (Raku keeps
                    // `pop @a` container-wrapped): `SinkPopCall` asks the
                    // callee, an imported routine included (`slack { Foo.new }`
                    // from Object::Delayed, #16331); only Failure/lazy handling
                    // applies to a builtin. Matches the method form `@a.pop;`.
                    self.emit_sink_pop_call(*name);
                    return;
                }

                // Every other statement call: the same call the expression form
                // compiles to (`CallFunc`, or `CallFuncNamed` when it carries named
                // arguments), then sink its value. These used to be two dedicated
                // opcodes, `ExecCall` (positional) and `ExecCallPairs` (named or
                // slip arguments) -- copies of call dispatch that drifted from
                // `CallFunc` repeatedly: NativeCall, builtin shadowing, EXPORT
                // hooks, sunk Failures, a value leaked onto the operand stack
                // (#9448), and a `warn` inside the call that could not be
                // `.resume`d (#9462).
                let call_expr = Expr::Call {
                    name: *name,
                    args: Self::call_args_to_expr_args(&rewritten_args),
                    listop: false,
                };
                self.compile_expr(&call_expr);
                // Sink context, as the normalized path above; a routine's own
                // result may run its `sink` (#11537).
                self.emit_sink_pop_call(*name);
            }
            // Loop control
            Stmt::Goto(expr) => {
                self.compile_expr(expr);
                self.code.emit(OpCode::Goto);
            }
            Stmt::Label { name, stmt } => {
                self.emit_label_marker(name);
                self.compile_stmt(stmt);
            }
            Stmt::Last(label) => {
                self.code.emit(OpCode::Last(label.clone()));
            }
            Stmt::Next(label) => {
                self.code.emit(OpCode::Next(label.clone()));
            }
            Stmt::Redo(label) => {
                self.code.emit(OpCode::Redo(label.clone()));
            }
            Stmt::Return(expr) => {
                // `return` hands back a copy, never the variable itself.
                let copied = self.return_is_routine().then_some(expr);
                let value_only = self.note_value_only(copied);
                // A returned closure escapes the routine frame (escape analysis).
                let cells = self.returned_slip_cells(expr);
                let returned = cells.as_ref().unwrap_or(expr);
                self.with_escape(true, |c| c.compile_expr(returned));
                self.value_only_expr = value_only;
                self.keep_returned_slice(expr);
                // `return |EXPR` flattens the return value before it reaches
                // the caller. Keep this distinct from returning a first-class
                // `.Slip`/`slip(...)` value, which must remain a Slip.
                if matches!(
                    expr,
                    Expr::Unary {
                        op: TokenKind::Pipe,
                        ..
                    }
                ) {
                    self.code.emit(OpCode::NormalizeReturnSlip);
                }
                // `return $k` of a plain parameter hands out the parameter's
                // read-only Scalar, as the bare tail does (#17094).
                if let Expr::Var(name) = expr
                    && self.return_is_routine()
                    && self.readonly_return_params.contains(name.as_str())
                {
                    self.emit_readonly_param_cell_for(name);
                }
                if self.in_routine_entry_phaser {
                    self.code.emit(OpCode::ReturnFromNonRoutine(false, false));
                } else if self.return_is_routine()
                    && self.definite_return_marks_nested
                    && !self.routine_top_stmt
                {
                    // A `return` nested in an inner block of a routine with a
                    // definite return value is the `return` sub: it returns
                    // its own argument, `Nil` included, never the definite
                    // value (#20539). The non-local form stamps the signal
                    // `ReturnOrigin::Nested`; the routine boundary catches it
                    // just the same.
                    self.code.emit(OpCode::ReturnFromNonRoutine(true, false));
                } else if self.return_is_routine() {
                    // ADR-20111: `return f(...)` forwards what `f` owes; the
                    // Return settles it (`Interpreter::settle_owed_return`).
                    if matches!(expr, Expr::Call { .. } | Expr::LvalueCall { .. })
                        && let Some(ip) = self.last_call_func_ip()
                    {
                        self.mark_owed_return_site(ip);
                    }
                    self.return_value_of(expr);
                    self.code.emit(OpCode::Return);
                } else {
                    self.code.emit(OpCode::ReturnFromNonRoutine(
                        self.return_lexically_in_routine(),
                        self.eval_context_dead_routine,
                    ));
                }
            }
            Stmt::Die(expr) if let Some(call) = fatalize::call_of_several_args("die", expr) => {
                self.compile_stmt(&Stmt::Expr(call));
            }
            Stmt::Die(expr) => {
                self.compile_expr(expr);
                // A bare comma list is several arguments; anything else is one.
                let list_arg = !matches!(expr, Expr::ArrayLiteral(_));
                // ADR-0072: a user `die` statement. Marked so a resume-capable
                // CATCH several frames up can be run INLINE here, at the throw
                // site, and `.resume` simply continues with the next statement.
                // The other `OpCode::Die` sites are compiler-generated errors,
                // some of them in value position (their consumer expects one
                // stack value), so resuming those would leave the stack short.
                self.code.emit(OpCode::Die {
                    user_throw: true,
                    list_arg,
                });
            }
            Stmt::Fail(expr)
                if self.in_routine_entry_phaser
                    || self.fatal_call_name(crate::sym!("fail")) != crate::sym!("fail") =>
            {
                match self.user_die_call(expr) {
                    Some(call) => self.compile_stmt(&Stmt::Expr(call)),
                    None => self.compile_stmt(&Stmt::Die(expr.clone())),
                }
            }
            Stmt::Fail(expr) if let Some(call) = fatalize::call_of_several_args("fail", expr) => {
                self.compile_stmt(&Stmt::Expr(call));
            }
            Stmt::Fail(expr) => {
                // A failed value is stored/propagated -> closure escapes.
                self.with_escape(true, |c| c.compile_expr(expr));
                self.code.emit(OpCode::Fail(
                    self.return_is_routine() || self.return_lexically_in_routine(),
                ));
            }
            Stmt::Proceed => {
                self.code.emit(OpCode::Proceed);
            }
            Stmt::Succeed => {
                if self.in_when_block {
                    self.compile_expr(&Self::succeed_of_when_block(Vec::new()));
                    self.code.emit(OpCode::Pop);
                } else {
                    self.code.emit(OpCode::Succeed);
                }
            }
            Stmt::ReactDone => {
                self.code.emit(OpCode::ReactDone);
            }
            Stmt::SupplyBodyDone => {
                self.code.emit(OpCode::SupplyBodyDone);
            }
            // MatchAssign (~~=): coerce value to string
            Stmt::Assign {
                name,
                expr,
                op: AssignOp::MatchAssign,
                ..
            } if name != "*PID" => {
                self.with_escape(true, |c| c.compile_expr(expr));
                self.code.emit(OpCode::StrCoerce);
                self.emit_set_named_var(name);
            }
            Stmt::Assign { .. } => {
                self.code.emit(OpCode::AssignReadOnly);
            }
            // Given/When/Default
            Stmt::Given {
                topic,
                body,
                is_statement_modifier,
                // `with_kind` records which source keyword desugared into this
                // `Given`; it changes nothing about how one executes.
                with_kind,
            } => {
                // `succeed when Int` in a block with a `when`: the signal is
                // for that block, not for the `$_` the modifier brings along.
                if self.in_when_block
                    && *is_statement_modifier
                    && matches!(topic, Expr::Var(name) if name == "_")
                    && let [
                        when @ Stmt::When {
                            is_statement_modifier: true,
                            ..
                        },
                    ] = &body[..]
                {
                    self.compile_stmt(when);
                    return;
                }
                if self.given_with_own_args(topic, body, *is_statement_modifier, |c, given| {
                    c.compile_stmt(given)
                }) {
                    return;
                }
                if !*is_statement_modifier
                    && !self.rw_tail_branch
                    && let Some(given) =
                        super::given_topic_slot::plain_pointy_topic_in_slot(topic, body)
                {
                    self.with_element_tag_pending = false;
                    self.compile_stmt(&given);
                    return;
                }
                let topic = Self::topic_variable(topic);
                // A `with`/`without` whose body cannot observe that `$_`
                // aliases the topic's container (`with_topic_alias.rs`) needs
                // no source tag: the topic is read as a plain value.
                let alias_unobservable = with_kind.is_some_and(|kind| {
                    super::with_topic_alias::with_topic_alias_unobservable(body, kind)
                });
                // The tail `given` of an `is rw` routine: every `when`/`default`
                // clause and the body's own last statement may be the value the
                // routine returns (#9060). Taken first so the topic never sees it.
                let rw_branch = std::mem::take(&mut self.rw_tail_branch);
                let element_tagged = std::mem::take(&mut self.with_element_tag_pending);
                // A `with X { ... }` whose block never uses its `$_` binds
                // none: the block runs as an `if` branch's does.
                if !rw_branch
                    && *with_kind == Some(crate::ast::GivenWithKind::BlockTopic)
                    && matches!(topic, Expr::Var(_))
                    && self.compile_topicless_with_block(body, element_tagged)
                {
                    return;
                }
                if !rw_branch
                    && !*is_statement_modifier
                    && self.compile_pointy_block_without_topic(topic, body, element_tagged)
                {
                    return;
                }
                // A pointy `-> $_ is copy` block starts with a parser-generated
                // lexical declaration carrying `VarMarks::pointy_copy`: the
                // topic becomes a fresh, writable copy with NO writeback to the
                // source. Detect that declaration so the topic is not marked
                // read-only (`given 42 -> $_ is copy` must allow `$_ = ...`) and
                // so a bare-variable topic is not tagged for writeback
                // (`given $x -> $_ is copy { $_ = ... }` leaves `$x` untouched).
                let is_copy_topic = body.first().is_some_and(|stmt| {
                    let stmt = crate::ast::var_marks::pointy_parameter(stmt);
                    matches!(
                        stmt,
                        Stmt::VarDecl { marks, .. } if marks.pointy_copy
                    )
                });
                // An lvalue container *element* topic (`given %h<k>` /
                // `given @a[i]`) aliases that element rw: both `$_ = ...` and
                // container mutations (`.push`) propagate to the element. Push
                // the element value and tag the (container, index) source so the
                // body's final `$_` is written back. `topic_readonly` is false.
                let writes = !is_copy_topic && topic_container::writes_given_topic(topic, body);
                let topic = writes
                    .then(|| Self::container_behind_item(topic))
                    .flatten()
                    .unwrap_or(topic);
                let (pointy_rw, pointy_must_hold) = self.writable_pointy_param(topic, body);
                let topic = Self::with_temp_topic(topic, pointy_rw);
                let element_source = match topic {
                    Expr::Index { .. } if pointy_rw && self.is_element_loop_source(topic) => None,
                    Expr::Index { .. } if !alias_unobservable => {
                        let mut path = Vec::new();
                        let root = topic.index_path(&mut path);
                        Self::container_var_name(root).map(|c| (c, root, path))
                    }
                    _ => None,
                };
                let has_element_source = element_source.is_some();
                let topic_readonly;
                let tagged_source;
                if let Some((container, root, path)) = element_source {
                    let container_idx = self.variable_name_constant(&container);
                    let observed = !topic_container::attribute_topic_unobservable(body);
                    if path.len() == 1 {
                        let (index, is_positional) = path[0];
                        self.compile_element_topic_root(root);
                        self.compile_expr(index);
                        self.code.emit(OpCode::TagElementSource {
                            container_idx,
                            positional: is_positional,
                            observed,
                        });
                    } else {
                        let positionals = path.iter().map(|(_, positional)| *positional).collect();
                        self.compile_element_topic_root(root);
                        for (index, _) in &path {
                            self.compile_expr(index);
                        }
                        self.code.emit(OpCode::TagElementSourcePath {
                            container_idx,
                            positionals,
                            observed,
                        });
                    }
                    self.fatalize_element_topic(topic);
                    // A slice is a List of the elements, no container.
                    topic_readonly = path
                        .last()
                        .is_some_and(|(index, _)| Self::for_index_is_slice(index));
                    tagged_source = false;
                } else {
                    // A `with`'s once-evaluated temp is read back exactly as its
                    // raw store left it: an rw call's deferred element token
                    // (`without slot(4) { $_ = 5 }`) must reach the topic
                    // unresolved, so the body's write lands in the element.
                    // A short-circuit choice (`given $a // 2`) tags whichever
                    // operand won, at run time (#20102).
                    let symbolic_topic = (!is_copy_topic && !alias_unobservable)
                        .then(|| {
                            self.symbolic_container_source(topic)
                                .or_else(|| self.assigned_element_source(topic))
                        })
                        .flatten();
                    let choice_topic = symbolic_topic.is_some()
                        || !is_copy_topic && !alias_unobservable && Self::is_choice_topic(topic);
                    // `given @a[0; 1]` and `given $o.list[0]` alias the element
                    // the subscript names through its own container (#23213).
                    let element_ref_topic =
                        !is_copy_topic && !alias_unobservable && self.is_element_loop_source(topic);
                    match topic {
                        _ if let Some(source) = &symbolic_topic => {
                            self.compile_choice_operand(source, false);
                        }
                        _ if choice_topic => self.compile_choice_topic(topic),
                        Expr::Var(name) if crate::with_desugar::is_tmp_name(name) => {
                            match self.local_map.get(name).copied() {
                                Some(slot) => {
                                    self.code.emit(OpCode::GetLocalRaw(slot));
                                }
                                None => self.compile_expr(topic),
                            }
                        }
                        // A method call topic (`given $obj.attr`) asks an `is rw`
                        // accessor for the attribute's container, so the topic
                        // aliases it rw, as in rakudo (#20067). Any other method,
                        // and a read-only accessor, ignores the marker and answers
                        // the value.
                        Expr::MethodCall { args, .. }
                            if args.is_empty() || Self::is_accessor_shaped_arg(topic) =>
                        {
                            self.compile_expr(topic);
                            self.mark_trailing_method_call_as_accessor_ref();
                        }
                        _ if element_ref_topic => self.compile_element_reference(topic),
                        // `given do { $y } { $_ = 3 }`: the tail of the block.
                        _ if writes && topic_container::is_block_topic(topic) => {
                            self.compile_block_topic(topic);
                        }
                        _ => self.compile_expr(topic),
                    }
                    // `given my $x = EXPR` (a scalar declaration used as the topic)
                    // aliases the freshly-declared `$x` rw, exactly like `given $x`,
                    // so `$_ = ...` / `s///` inside the block write back to `$x`.
                    // The declaration is wrapped in a `DoStmt`; the VarDecl name has
                    // no sigil for scalars (arrays/hashes carry `@`/`%`).
                    // Parentheses (`given (my $x = EXPR)`) change nothing.
                    let mut decl_topic = topic;
                    while let Expr::Grouped(inner) = decl_topic {
                        decl_topic = inner;
                    }
                    let topic_decl_scalar = match decl_topic {
                        Expr::DoStmt(inner) => match inner.as_ref() {
                            Stmt::VarDecl { name, .. }
                                if !name.starts_with('@')
                                    && !name.starts_with('%')
                                    && !name.starts_with('&') =>
                            {
                                Some(name.clone())
                            }
                            _ => None,
                        },
                        _ => None,
                    };
                    // `is copy` makes a detached copy, so suppress the
                    // source-writeback tag even for a bare-variable topic.
                    let with_tmp_source = match topic {
                        Expr::Var(name) => self.with_tmp_sources.get(name).cloned(),
                        _ => None,
                    };
                    // `given &c { $_ = { 5 } }`: the variable `&c`.
                    let code_topic = self.code_variable_key(topic);
                    let source_name = if is_copy_topic || alias_unobservable || choice_topic {
                        None
                    } else if with_tmp_source.is_some() {
                        with_tmp_source
                    } else {
                        topic
                            .container_var_key()
                            .or_else(|| self.sigilless_local_container_name(topic))
                            .or_else(|| topic_decl_scalar.clone())
                            .or_else(|| code_topic.clone())
                    };
                    if let Some(source_name) = source_name {
                        self.tag_topic_source(&source_name, body, pointy_rw);
                    }
                    // The topic names its source only if it ends in a tag (the
                    // one just emitted, or an assignment topic's own).
                    tagged_source = choice_topic
                        || matches!(
                            self.code.ops.last(),
                            Some(OpCode::TagContainerRef(..) | OpCode::TagContainerRefReversed(..))
                        );
                    // A scalar assignment expression evaluates to its target
                    // container, just as a bare `$x` does. Its trailing tag
                    // identifies the writeback source. Array/hash assignments
                    // still yield read-only topics, and `:=` may bind a scalar
                    // to an immutable value.
                    let mut assignment_topic = topic;
                    while let Expr::Grouped(inner) = assignment_topic {
                        assignment_topic = inner;
                    }
                    let scalar_assignment_topic = match assignment_topic {
                        Expr::AssignExpr { name, is_bind, .. } => {
                            !*is_bind
                                && !name.starts_with('@')
                                && !name.starts_with('%')
                                && !name.starts_with('&')
                        }
                        Expr::CompoundAssign { expanded, .. } => matches!(
                            expanded.as_ref(),
                            Expr::AssignExpr { name, is_bind: false, .. }
                                if !name.starts_with('@')
                                    && !name.starts_with('%')
                                    && !name.starts_with('&')
                        ),
                        _ => false,
                    };
                    // The topic is read-only unless it is a bare scalar variable
                    // (`given $x` aliases `$x` rw), a scalar declaration topic
                    // (`given my $x = ...`), or an `is copy` writable copy.
                    // `given @a` / `given 42` / `given expr()` are read-only (Raku
                    // errors on `$_ = ...`).
                    // A choice topic is read-only exactly when the operand it
                    // chose is not a variable: the `Given` op decides that from
                    // the tag the chosen branch left (or cleared). An element
                    // read for its container is judged there as well.
                    topic_readonly = !is_copy_topic
                        && !choice_topic
                        && !matches!(topic, Expr::Var(name) if !self.with_value_temps.contains(name))
                        && topic_decl_scalar.is_none()
                        && code_topic.is_none()
                        && !(scalar_assignment_topic && tagged_source);
                }
                // A pointy block (`given @a -> @p { ... }`) starts with a
                // parser-generated synthetic declaration containing a bound declaration.
                // Record that bound parameter so topic-source writeback reads its
                // final value (e.g. after `@p.push`) instead of `$_`, propagating
                // the mutation back to the source. `is copy` carries a declaration
                // marker instead, so it is not detected here and does not write
                // back.
                // A native-typed pointy param (`given $x -> int $v is rw {...}`)
                // cannot use `:=` (see `pointy_topic_bind`'s native branch), so
                // it carries `VarMarks::pointy_native_param` instead of `VarMarks::bound` —
                // either bare (`is rw`) or wrapped in a `SyntheticBlock` with a
                // trailing `MarkReadonly` (the default, readonly case).
                let is_pointy_native_decl = |s: &Stmt| matches!(s, Stmt::VarDecl { marks, .. } if marks.pointy_native_param);
                let param_name_of = |inner: &[Stmt]| {
                    inner.iter().find_map(|s| match s {
                        Stmt::VarDecl { name, .. }
                            if !name.starts_with('!')
                                && !name.starts_with('.')
                                && !name.starts_with('&')
                                && name != crate::ast::PARENS_PARAM =>
                        {
                            Some(name.clone())
                        }
                        _ => None,
                    })
                };
                let pointy_param_name =
                    match body.first().map(crate::ast::var_marks::pointy_parameter) {
                        // `my $x := $_ given 5` declares a variable of the scope
                        // around it; a modifier has no parameter.
                        Some(group @ crate::ast::sequence!(inner))
                            if !*is_statement_modifier
                                && (matches!(group, Stmt::BindGroup(_))
                                    || inner.iter().any(is_pointy_native_decl)) =>
                        {
                            param_name_of(inner)
                        }
                        Some(s @ Stmt::VarDecl { name, .. }) if is_pointy_native_decl(s) => {
                            Some(name.clone())
                        }
                        _ => None,
                    };
                // A scalar placeholder in the body is the given/with BLOCK's
                // parameter, bound to the topic (`with 2 { $^a == 3 ?? … }`
                // sees 2). The topic value is on the stack here; keep a copy
                // for the binding, mirroring the If arm's cond placeholder.
                //
                // A `given` STATEMENT MODIFIER introduces no block, so a
                // placeholder in its body belongs to the enclosing routine and
                // is already bound as one of its parameters (see the matching
                // `is_statement_modifier` arm in `collect_ph_stmt_shallow`).
                // Rebinding it to the topic here made
                // `sub ROL64 { ($^a … $_ …) given $^n%64 }` read the topic for
                // `$^a` instead of the first argument.
                if !*is_statement_modifier {
                    // ADR-0048 D3's shared bind. `Dup` only when a scalar
                    // placeholder will actually consume the copy -- the topic
                    // itself must stay on the stack for `OpCode::Given`.
                    if Self::inlined_body_binds_supplied_value(body) {
                        self.code.emit(OpCode::Dup);
                    }
                    self.emit_inlined_body_placeholder_binds(body, ArgSupply::Topic);
                    self.emit_given_args(topic);
                }
                self.pointy_param_must_hold = pointy_must_hold;
                let restore_outer_topic = body
                    .first()
                    .is_some_and(crate::ast::var_marks::restores_pointy_given_topic);
                let has_pointy_topic_binding = pointy_param_name.is_some()
                    || is_copy_topic
                    || restore_outer_topic
                    || body
                        .first()
                        .is_some_and(crate::ast::var_marks::binds_plain_pointy_topic);
                let pointy_param_idx =
                    pointy_param_name.map(|name| self.code.add_constant(Value::str(name)));
                // ADR-19613: a body that reads `$_` only through the compiler
                // gets a slot of its own, and the op binds nothing by name.
                // The element, pointy and `is copy` topics, and the tail
                // `given` of an `is rw` routine, keep their by-name machinery.
                // ADR-22515: a `when`/`default` ladder is slot-closed clause by
                // clause, and flattens into jumps.
                // Whether the body may run between `GivenEnter` and
                // `GivenLeave`, with no scope of its own around it.
                let needs_no_scope = (*is_statement_modifier
                    || !self.branch_takes_names_back(body) && !Self::has_let_deep(body))
                    && !Self::given_body_needs_phaser_scope(body)
                    && !Self::has_catch_or_control(body)
                    && Self::import_region_start(body).is_none()
                    && !super::body_scans::declares_dynamic_local(body);
                // A ladder kept as clause ops matches the `$_` of the env, so
                // it may not have a slot.
                let ladder_shape = (needs_no_scope
                    && !has_element_source
                    && !has_pointy_topic_binding
                    && pointy_param_idx.is_none()
                    && !rw_branch
                    && !*is_statement_modifier)
                    .then(|| Self::given_ladder_shape(body, topic_readonly))
                    .flatten();
                let ladder = ladder_shape.is_some();
                let catching_ladder = ladder_shape == Some(true);
                let topic_slot = if has_element_source
                    || has_pointy_topic_binding
                    || pointy_param_idx.is_some()
                    || rw_branch
                {
                    None
                } else if ladder {
                    Some(self.alloc_fresh_local(crate::symbol::wk::given_topic().as_str()))
                } else {
                    // An element's topic is written back by name, which a bare
                    // `$_` argument in a slot of its own would miss.
                    self.alloc_topic_slot(body, topic_readonly, element_tagged)
                };
                let takes_succeed = !ladder && Self::takes_succeed_calls(body);
                let inline_given = topic_slot.is_some() && needs_no_scope;
                let given_idx = if inline_given {
                    self.code.emit(OpCode::GivenEnter {
                        slot: topic_slot.unwrap(),
                        topic_readonly,
                        tagged_source,
                        catch: None,
                    })
                } else {
                    self.code.emit(OpCode::Given {
                        body_end: 0,
                        topic_readonly,
                        pointy_param_idx,
                        restore_outer_topic,
                        has_pointy_topic_binding,
                        pointy_rw,
                        tagged_source,
                        topic_slot,
                    })
                };
                let topic_native = self.native_item_type(topic);
                let topic_scope = self.enter_topic_slot_scope(
                    topic_slot,
                    topic_readonly,
                    matches!(super::topic_choice::peel_grouped(topic), Expr::Literal(_)),
                );
                let outer_native = self.enter_native_topic(topic_native);
                let (outer_when, succeed_taker) = if takes_succeed {
                    (
                        self.enter_barrier_block(body),
                        self.emit_succeed_taker(body),
                    )
                } else {
                    (self.enter_when_block(body, true), None)
                };
                let block_local_idx =
                    (!*is_statement_modifier && self.branch_takes_names_back(body)).then(|| {
                        self.code.emit(OpCode::BlockLocalScope {
                            body_end: 0,
                            succeed_boundary: false,
                        })
                    });
                // `given`/`with` bodies are blocks too. Keep their own
                // `let`/`temp` saves inside the topicalizer, so a `with`
                // branch resolves a save before execution continues after the
                // enclosing `if`.
                //
                // A STATEMENT MODIFIER is the exception, for the same reason it
                // is excluded from the topic rebind, the block-local scope and
                // the dynamic scope above: `EXPR with $c` is not a block, so it
                // opens no `let`/`temp` scope and the save belongs to the
                // enclosing routine. `temp $x = 2 with $c; say $x` must still
                // see `2`; this frame restored it at the modifier instead. That
                // was invisible while the restore wrote only the mirror slot and
                // `env`, and became a DESTROYED attribute once the restore
                // started writing `self`'s cell too -- Template::Mustache's
                // `temp $!logger.level = $_ with $log-level` lost its logger.
                let needs_value = Self::has_real_let_deep(body);
                let let_frame = (Self::has_let_deep(body) && !*is_statement_modifier).then(|| {
                    self.code.emit(OpCode::LetBlock {
                        body_end: 0,
                        value_on_stack: needs_value,
                    })
                });
                let saved_scope = (!*is_statement_modifier).then(|| {
                    let mut saved = self.push_dynamic_scope_lexical();
                    self.open_own_match_var(&mut saved, body);
                    saved
                });
                // A `given`/`with` body is a block the enclosing block re-clones
                // on every execution, so its own `state` restarts each time
                // (`for 1..3 { with $_ { state $n = 0; print ++$n } }` prints
                // 111) -- see `OpCode::ResetStateLocals`. A statement modifier
                // has no block of its own.
                let state_reset = self.emit_branch_state_reset(body, *is_statement_modifier);
                // What the body imports is lexical to it. A phaser block opens
                // the region itself.
                let phaser_scope = Self::given_body_needs_phaser_scope(body);
                let import_region = (!phaser_scope && !*is_statement_modifier)
                    .then(|| self.open_import_scope_region(body));
                if phaser_scope {
                    // A `given`/`with` body with a LEAVE/KEEP/UNDO phaser is a
                    // real block scope. Like every other `given`, it nets one
                    // value (`stmt_nets_a_stack_value`): a non-final statement
                    // pops it, a final one is the enclosing block's value
                    // (`sub f { with $x { LEAVE ...; "v" } }` returns "v").
                    // `Push`, not `ReturnViaTopic`: routing the trailing value
                    // through `SetTopic` would clobber the topic a LEAVE
                    // phaser reads (`given open $path { LEAVE .close; ... }`).
                    self.compile_unhoisted_phaser_block(body, PhaserBlockResult::Push);
                } else if Self::has_catch_or_control(body) {
                    // Like every other `given` body, the implicit try nets the
                    // body's value (`stmt_nets_a_stack_value`): a non-final
                    // statement pops it, a final one is the routine's value.
                    self.next_try_is_block = true;
                    self.compile_implicit_try(body);
                } else {
                    // A `my $*x` of a `given`/`with` body shadows the enclosing
                    // dynamic binding for the body only, and the branch scope's
                    // shadow-only restore does not take it back: run such a body
                    // as a real block (a pointy or `is copy` topic keeps its own
                    // binding shape, so it is left alone).
                    let scoped_body;
                    let body: &Vec<Stmt> = if ladder {
                        self.begin_block_lexical_routines(body);
                        body
                    } else if !*is_statement_modifier
                        && !has_pointy_topic_binding
                        && super::body_scans::declares_dynamic_local(body)
                    {
                        scoped_body = vec![Stmt::Expr(Expr::DoBlock {
                            body: body.clone(),
                            label: None,
                            origin: crate::ast::DoBlockOrigin::SourceBlock,
                        })];
                        &scoped_body
                    } else {
                        // ADR-20766: the body's own routines may be frame
                        // lexicals of this block, and the whole body sees them.
                        if !*is_statement_modifier {
                            self.hoist_sub_decls(body, true);
                        }
                        body
                    };
                    if ladder && let Some(slot) = topic_slot {
                        self.compile_given_ladder(body, slot, given_idx, catching_ladder);
                    }
                    for (i, s) in body.iter().enumerate().filter(|_| !ladder) {
                        let is_last = i == body.len() - 1;
                        self.rw_tail_branch = rw_branch
                            && (is_last || matches!(s, Stmt::When { .. } | Stmt::Default(_)));
                        if is_last && Self::declares_pointy_param(s) {
                            // A pointy block with no statement answers Nil.
                            self.compile_stmt_before_value(s);
                            self.emit_nil_value();
                        } else if is_last {
                            if !self.compile_when_tail_stmt(s) {
                                self.compile_stmt(s);
                            }
                        } else {
                            self.compile_stmt_before_value(s);
                        }
                        self.rw_tail_branch = false;
                    }
                }
                if let Some(region) = import_region {
                    self.close_import_scope_region(region);
                }
                self.patch_nested_block_state_reset(state_reset);
                if let Some(idx) = let_frame {
                    self.code.patch_let_block_end(idx);
                }
                if let Some(saved) = saved_scope {
                    self.pop_dynamic_scope_lexical(saved);
                }
                if let Some(idx) = block_local_idx {
                    self.code.patch_block_local_body_end(idx);
                }
                self.close_succeed_taker(succeed_taker);
                self.in_when_block = outer_when;
                self.leave_native_topic(outer_native);
                self.leave_topic_slot_scope(topic_scope);
                if inline_given {
                    self.code.emit(OpCode::GivenLeave);
                } else {
                    self.code.patch_body_end(given_idx);
                }
            }
            Stmt::When {
                cond,
                body,
                is_statement_modifier,
            } => {
                let rw_branch = std::mem::take(&mut self.rw_tail_branch);
                let topic = Expr::Var("_".to_string());
                match super::topic_writing_matcher::topic_writing_call(&topic, cond) {
                    Some(call) => self.compile_expr(&call),
                    None => self.compile_expr(cond),
                }
                let when_idx = self.code.emit(OpCode::When {
                    body_end: 0,
                    statement_modifier: *is_statement_modifier,
                    matcher_kind: Self::when_matcher_kind(cond),
                });
                let block_local_idx = self.branch_takes_names_back(body).then(|| {
                    self.code.emit(OpCode::BlockLocalScope {
                        body_end: 0,
                        succeed_boundary: false,
                    })
                });
                let mut saved_scope = self.push_dynamic_scope_lexical();
                if !*is_statement_modifier {
                    self.open_own_match_var(&mut saved_scope, body);
                }
                // A `when` body is a block the enclosing block re-clones on every
                // execution, so its own `state` restarts each time -- see
                // `OpCode::ResetStateLocals`. A statement-modifier `when` has no
                // block of its own.
                let has_handler = Self::has_catch_or_control(body);
                let import_region = (!*is_statement_modifier
                    && (has_handler || !Self::has_inline_scope_phasers(body)))
                .then(|| self.open_import_scope_region(body));
                if !*is_statement_modifier && !has_handler {
                    self.hoist_sub_decls(body, true);
                }
                let state_reset = self.emit_branch_state_reset(body, *is_statement_modifier);
                // ADR-0048 D3: a `when` body is a Block raku invokes with ZERO
                // arguments (`{ when 5 { $^c } }.arity` is 0), so any placeholder
                // it declares is an unsatisfied parameter. Emitted INSIDE the
                // `When` region: a non-matching `when` never invokes its body and
                // must not raise (`given 5 { when 6 { $^c }; say "no match" }`
                // prints "no match" in raku).
                self.emit_inlined_body_placeholder_binds(body, ArgSupply::None);
                if has_handler {
                    // The region leaves the value the clause succeeds with.
                    self.next_try_is_block = true;
                    self.rw_tail_branch = rw_branch;
                    self.compile_implicit_try(body);
                }
                // A body with ENTER/LEAVE/KEEP/UNDO phasers is a real block
                // scope: its LEAVE fires however the clause exits (a matched
                // body succeeds, or dies), with the body's value still left
                // for the `When` op to succeed with -- as an `if` branch does.
                else if Self::has_inline_scope_phasers(body) {
                    self.compile_phaser_block_scope(body, PhaserBlockResult::Push);
                } else {
                    self.compile_clause_stmts(body, rw_branch);
                }
                self.patch_nested_block_state_reset(state_reset);
                if let Some(region) = import_region {
                    self.close_import_scope_region(region);
                }
                self.pop_dynamic_scope_lexical(saved_scope);
                if let Some(idx) = block_local_idx {
                    self.code.patch_block_local_body_end(idx);
                }
                self.code.patch_body_end(when_idx);
            }
            // ADR-0048 Phase 2: `default {}` does not take a signature in
            // raku (`$^c` used directly inside one is `X::Placeholder::Block`,
            // even though `default` itself binds the topic). Guard placed
            // before the real `Stmt::Default` arm below, mirroring the
            // existing `ClassDecl`/`RoleDecl` pattern.
            Stmt::Default(body) if self.emit_block_placeholder_die(body) => {}
            Stmt::Default(body) => {
                let rw_branch = std::mem::take(&mut self.rw_tail_branch);
                let default_idx = self.code.emit(OpCode::Default { body_end: 0 });
                let block_local_idx = self.branch_takes_names_back(body).then(|| {
                    self.code.emit(OpCode::BlockLocalScope {
                        body_end: 0,
                        succeed_boundary: false,
                    })
                });
                let mut saved_scope = self.push_dynamic_scope_lexical();
                self.open_own_match_var(&mut saved_scope, body);
                let import_region = (Self::has_catch_or_control(body)
                    || !Self::has_inline_scope_phasers(body))
                .then(|| self.open_import_scope_region(body));
                if !Self::has_catch_or_control(body) {
                    self.hoist_sub_decls(body, true);
                }
                // Like a `when` body: a re-cloned block, so its `state` restarts.
                let state_reset = self.emit_nested_block_state_reset(body);
                if Self::has_catch_or_control(body) {
                    // The region leaves the value the clause succeeds with.
                    self.next_try_is_block = true;
                    self.rw_tail_branch = rw_branch;
                    self.compile_implicit_try(body);
                } else if Self::has_inline_scope_phasers(body) {
                    // As for a `when` body: a phaser block scope.
                    self.compile_phaser_block_scope(body, PhaserBlockResult::Push);
                } else {
                    self.compile_clause_stmts(body, rw_branch);
                }
                self.patch_nested_block_state_reset(state_reset);
                if let Some(region) = import_region {
                    self.close_import_scope_region(region);
                }
                self.pop_dynamic_scope_lexical(saved_scope);
                if let Some(idx) = block_local_idx {
                    self.code.patch_block_local_body_end(idx);
                }
                self.code.patch_body_end(default_idx);
            }
            // Repeat loop (repeat while / repeat until)
            Stmt::Loop {
                init,
                cond,
                step,
                body,
                repeat,
                label,
                is_until,
                ..
            } if *repeat => {
                self.compile_repeat_loop(init, cond, step, body, label, *is_until);
            }
            Stmt::Loop { .. } => unreachable!("loop repeat flag is exhaustive"),
            // --- No-ops: these statements are handled elsewhere ---
            // CATCH/CONTROL are extracted by compile_try/compile_body_with_implicit_try
            Stmt::Catch(_) | Stmt::Control(_) => {}
            // A `DOC` phaser runs only under `--doc` , where `doc_mode` makes it the phaser it holds.
            Stmt::DocPhaser(_) => {}
            // HasDecl outside class context.
            Stmt::HasDecl { is_our, is_my, .. } => {
                // `our $.x` / `my $.x` in the mainline declares nothing; the
                // parser gave the worry. Only `has $.x` is fatal.
                if *is_our || *is_my {
                    return;
                }
                // `Stmt::HasDecl::name` is already the bare (twigil-free) name
                // and `sigil` is always `$`/`@`/`%` (the parser never produces
                // `.`/`!`), so `CompiledAttrDecl::from_stmt`'s fields match
                // this arm's historical `bare`/`sigil_ch` derivation exactly.
                // Inside a class its default can read what is declared around
                // this statement, which gives it to the attribute when it runs.
                let (decl, routines) = self.nested_attr_decl(stmt);
                let twigil = if decl.is_public { "." } else { "!" };
                let full_name = format!("{}{}{}", decl.sigil, twigil, decl.name);
                let mut attrs = std::collections::HashMap::new();
                let err = if let Some(pkg_kind) = self.current_package_kind {
                    // Inside a `module`/`package` body: a package cannot hold
                    // attributes — X::Attribute::Package.
                    let kind_str = pkg_kind.as_str();
                    let message = format!(
                        "A {} cannot have attributes, but you tried to declare '{}'",
                        kind_str, full_name
                    );
                    attrs.insert("name".to_string(), Value::str(full_name));
                    attrs.insert("package-kind".to_string(), Value::str(kind_str.to_string()));
                    attrs.insert("message".to_string(), Value::str(message));
                    Value::make_instance(Symbol::intern("X::Attribute::Package"), attrs)
                } else {
                    // Mainline: no enclosing package at all — X::Attribute::NoPackage.
                    let message = format!(
                        "You cannot declare attribute '{}' here; maybe you'd like a class or a role?",
                        full_name
                    );
                    attrs.insert("name".to_string(), Value::str(full_name));
                    attrs.insert("message".to_string(), Value::str(message));
                    Value::make_instance(Symbol::intern("X::Attribute::NoPackage"), attrs)
                };
                // A `has` reaching the VM arises from mainline / EVAL'd source
                // (a class's own top-level `has` is collected declaratively by
                // `register_class_decl`, never compiled this way), or from one
                // nested inside a `sub`/`method`/control-flow block within a
                // class body (#8441 gap 1) — `self.current_package` is that
                // class's name in the latter case (`compile_method_body` calls
                // `set_current_package` before compiling the method body this
                // statement lives in), "GLOBAL" for genuine mainline source.
                // A sub/method/closure body itself compiles with
                // `current_package` overwritten by a synthetic
                // `Pkg::&<closure>/N` state-scope pseudo-package (purely for
                // `state`-variable key uniqueness); `self.enclosing_package`
                // is captured before that override and is the real declaring
                // package (see `Compiler::qualify_our_variable_name`'s doc
                // comment) when set, falling back to stripping the `::&...`
                // suffix from `current_package` itself otherwise. Emit a
                // runtime op that, when a class is currently being defined
                // (`class Foo { BEGIN EVAL q[has $.x] }`), registers the
                // attribute onto that class; when the real enclosing class
                // already has this exact attribute (the nested-declaration
                // case, #8441 gap 1), no-ops; otherwise throws the error
                // above.
                let enclosing_class = self.enclosing_package.clone().unwrap_or_else(|| {
                    self.current_package
                        .split("::&")
                        .next()
                        .unwrap_or(&self.current_package)
                        .to_string()
                });
                let spec = crate::opcode::RuntimeHasDeclSpec {
                    decl,
                    routines,
                    error: err,
                    enclosing_class,
                };
                self.code.emit(OpCode::RuntimeHasDecl(Box::new(spec)));
            }
            // DoesDecl/TrustsDecl outside class context are no-ops
            Stmt::DoesDecl { .. } | Stmt::TrustsDecl { .. } => {}

            // --- Take (gather/take) ---
            Stmt::Take(expr, kind) => self.compile_take(expr, *kind, false),

            // ADR-0048 Phase 2: `react {}` does not take a signature in raku.
            Stmt::React { body, .. } if self.emit_block_placeholder_die(body) => {}
            // --- React: a block handed to whoever waits for it ---
            Stmt::React { body, .. } => {
                let body = super::sunk_tail::sunk_body(body).unwrap_or_else(|| body.clone());
                self.compile_expr(&crate::rakuast::react_block(body));
                self.code.emit(OpCode::ReactScope);
            }

            // ADR-0048 Phase 2: `module`/`package`/`grammar` bodies do not
            // take a signature in raku (unlike `role`, D7/Phase 5).
            Stmt::Package { body, .. } if self.emit_block_placeholder_die(body) => {}
            // --- Package scope ---
            Stmt::Package {
                name,
                body,
                kind,
                custom_traits,
                is_unit,
                is_my,
                decl_id,
                ..
            } => {
                let qualified_name = self.qualify_package_name(name.as_str());
                // Detect stub body: `module Foo { ... }` — body is a stub operator
                self.shadow_term_with_type(name.as_str(), *is_my);
                let is_stub_body = Self::is_stub_class_body(body);
                if *is_unit {
                    // unit module/package — set package for the rest of the scope
                    self.current_package = qualified_name.clone();
                    // An `EVAL`'d unit starts with its caller's package.
                    self.enclosing_package = None;
                    self.in_unit_package = true;
                    self.enter_package_body_level(&[], false);
                    // A `grammar` body legitimately holds attributes; only
                    // `module`/`package` bodies reject `has`.
                    if !matches!(kind, crate::ast::PackageKind::Grammar) {
                        self.current_package_kind = Some(*kind);
                    }
                    // Register the package name so it's accessible as a value
                    let name_idx = self.code.add_constant(Value::str(qualified_name));
                    self.code.emit(OpCode::RegisterPackage { name_idx });
                    self.code.emit(OpCode::SetPackageKind {
                        name_idx,
                        kind: *kind,
                        declare_ancestors: true,
                    });
                    self.emit_package_traits(Some(name_idx), custom_traits, None);
                    // Keep the runtime package in step with the compiler's, so
                    // routines declared after this point register under
                    // `Foo::name` instead of leaking into `GLOBAL::` (PLAN 8.22).
                    self.code.emit(OpCode::SetCurrentPackage { name_idx });
                } else if is_stub_body {
                    // Stub package — register name but don't execute the body
                    let name_idx = self.code.add_constant(Value::str(qualified_name.clone()));
                    self.code.emit(OpCode::RegisterPackage { name_idx });
                    self.code.emit(OpCode::SetPackageKind {
                        name_idx,
                        kind: *kind,
                        declare_ancestors: true,
                    });
                    self.emit_package_traits(Some(name_idx), custom_traits, None);
                    // The definition of a `my` stub is stored under a name of
                    // its own, so the stub is told from an `our` one too.
                    let stub_idx = if *is_my {
                        let stub = crate::value::my_package_stub_name(&qualified_name);
                        self.code.add_constant(Value::str(stub))
                    } else {
                        name_idx
                    };
                    self.code
                        .emit(OpCode::RegisterPackageStub { name_idx: stub_idx });
                } else {
                    // A `my package` is stored under its declaration's own name
                    // (`Name\0<decl_id>`), as a `my class` is: two declarations of
                    // one name keep separate stashes (#17477).
                    let own_name = Self::keeps_package_name(name.as_str());
                    let qualified_name = if *is_my && *decl_id != 0 && !own_name {
                        format!("{qualified_name}\u{0}{decl_id}")
                    } else {
                        qualified_name
                    };
                    let name_idx = self.code.add_constant(Value::str(qualified_name.clone()));
                    // Non-unit package declarations also produce a type object value.
                    if *is_my {
                        self.code.emit(OpCode::RegisterPackageMy { name_idx });
                    } else {
                        self.code.emit(OpCode::RegisterPackage { name_idx });
                    }
                    self.code.emit(OpCode::SetPackageKind {
                        name_idx,
                        kind: *kind,
                        declare_ancestors: !*is_my,
                    });
                    let site = super::package_traits::TraitSite {
                        decl_id: *decl_id,
                        shell: false,
                    };
                    self.emit_package_traits(Some(name_idx), custom_traits, Some(site));
                    // Clear any previous stub status for this package
                    self.code.emit(OpCode::ClearPackageStub { name_idx });
                    let pkg_idx = self.code.emit(OpCode::PackageScope {
                        name_idx,
                        body_end: 0,
                        lexicals_idx: crate::opcode::NO_PACKAGE_LEXICALS,
                        decls_idx: u32::MAX,
                        own_slots_idx: u32::MAX,
                        slots_idx: u32::MAX,
                    });
                    let saved_package = self.current_package.clone();
                    let saved_in_unit = self.in_unit_package;
                    let saved_package_kind = self.current_package_kind;
                    // `$?PACKAGE` in the block is the block's package, also
                    // inside a routine whose own enclosing package is set.
                    let saved_enclosing = self.enclosing_package.take();
                    let around_homes = self.enter_package_homes();
                    self.current_package = qualified_name;
                    // Inside a non-unit `module Foo { ... }` block, runtime
                    // PackageScope handles the package context, so we must
                    // not pre-qualify nested class/role decls here.
                    self.in_unit_package = false;
                    // A `grammar` body legitimately holds attributes; only
                    // `module`/`package` bodies reject `has`.
                    self.current_package_kind = if matches!(kind, crate::ast::PackageKind::Grammar)
                    {
                        None
                    } else {
                        Some(*kind)
                    };
                    // Hoist `my sub` declarations so they are visible to earlier
                    // statements in the same package block (a `my sub` is lexically
                    // scoped and compile-time-visible throughout its block). Without
                    // this, a forward reference inside `package P { f(); my sub f {…} }`
                    // failed with "Unknown function". Sub bodies and inline blocks
                    // already hoist; the non-unit package body did not.
                    //
                    // The body is a lexical scope of its own: a `constant` or
                    // sigilless term it declares must stop resolving to its local
                    // slot once the body exits (`PackageScope` restores the
                    // frame's locals then). Outside the package it is reachable
                    // only by its package name or through an import (#10558).
                    // The names the body's own scope declares: the exit must
                    // not mistake them for writes to an enclosing lexical
                    // (#13428).
                    let locals_from = self.code.locals.len();
                    let saved_our_names = self.enter_eval_package_our_names(body);
                    self.block_decl_tracker
                        .push((self.decl_scope_depth + 1, Vec::new()));
                    let lexical_scope = self.push_dynamic_scope_lexical();
                    let has_handler = Self::has_catch_or_control(body);
                    let outer_level = self.enter_package_body_level(body, has_handler);
                    // The body's own `use fatal` covers all of it.
                    let saved_fatal_cancelled = self.fatal_pragma_cancelled;
                    let saved_fatalize_calls = self.fatalize_calls;
                    self.enter_fatal_scope(body);
                    let outer_split = std::mem::take(&mut self.package_body_split);
                    let outer_constants = self.enter_package_body_constants(body);
                    let outer_imports = self.imported_terms_around_body();
                    self.hoist_sub_decls(body, true);
                    self.hoist_type_decl_shells(body);
                    self.compile_package_body_stmts(body, has_handler);
                    self.leave_body_imported_terms(outer_imports, body);
                    self.fatalize_calls = saved_fatalize_calls;
                    self.fatal_pragma_cancelled = saved_fatal_cancelled;
                    self.type_body_constants = outer_constants;
                    self.package_body_level = outer_level;
                    self.package_body_split = outer_split;
                    let own_my = self.scope_my_beside_our();
                    self.pop_dynamic_scope_lexical(lexical_scope);
                    self.package_runtime_our_names = saved_our_names;
                    let (_, decls) = self.block_decl_tracker.pop().unwrap_or_default();
                    self.set_package_scope_own_slots(
                        pkg_idx,
                        locals_from,
                        decls.iter().map(String::as_str),
                    );
                    if !decls.is_empty() {
                        let decls = self.code.add_constant(Value::array(
                            decls
                                .into_iter()
                                .map(Value::str)
                                .chain(own_my.into_iter().map(|n| Value::pair(n, Value::TRUE)))
                                .collect::<Vec<_>>(),
                        ));
                        if let OpCode::PackageScope { decls_idx, .. } = &mut self.code.ops[pkg_idx]
                        {
                            *decls_idx = decls;
                        }
                    }
                    self.current_package = saved_package;
                    self.leave_package_homes(around_homes);
                    self.enclosing_package = saved_enclosing;
                    self.in_unit_package = saved_in_unit;
                    self.current_package_kind = saved_package_kind;
                    self.code.patch_body_end(pkg_idx);
                }
            }

            Stmt::PackageRuntimeBody { body, .. } => {
                let outer_imports = self.imported_terms_around_body();
                self.compile_package_runtime_body(stmt);
                self.leave_body_imported_terms(outer_imports, body);
            }

            // ADR-0048 Phase 2: no phaser body takes a signature in raku
            // (`$^c` inside `BEGIN`/`ENTER`/`LEAVE`/`CONTROL`/`CATCH`/... is
            // `X::Placeholder::Block`). This covers every `Stmt::Phaser` kind
            // that reaches `compile_stmt` directly (BEGIN/CHECK/INIT/ENTER at
            // top level/END/PRE/POST, per the arms below); LEAVE/KEEP/UNDO/
            // FIRST/NEXT/LAST/CLOSE are extracted and compiled elsewhere
            // (`helpers_block_inline.rs`, `expand_loop_phasers`) before ever
            // reaching this match, so they are not covered by this guard —
            // left as a known gap for a follow-up.
            // A `Str.AST` unit's `BEGIN` that already ran (ADR-18342 D3):
            // only what it left is written, where the prologue writes it.
            Stmt::BeginRan { begin, left, value } => {
                self.compile_stmt(&Stmt::ran_begin_replay(begin, left, value.as_ref()));
            }
            // A module `BEGIN` that ran at the module's parse with an effect
            // the precompilation entry cannot record (ADR-21056 A2), when no
            // load path settled it first (`settle_begins_ran_at_parse`): the
            // replay in the process that ran it, which no cache may keep;
            // the body as written otherwise.
            Stmt::BeginRanAtParse { body, replay } => {
                if replay.is_some() {
                    crate::compiler::compile_inputs::mark_uncacheable(
                        "a module BEGIN ran at its parse with an effect the entry cannot record",
                    );
                }
                for s in replay.as_ref().unwrap_or(body) {
                    self.compile_stmt_of_sunk_block(s);
                }
            }
            Stmt::Phaser {
                kind, bare, body, ..
            } if !kind.shares_parameters(*bare) && self.emit_block_placeholder_die(body) => {}
            // --- Phaser (BEGIN/CHECK/INIT) ---
            // These are extracted before compilation by extract_check_init_phasers()
            // and run in the correct order. If one remains (e.g. inside a sub body),
            // compile it inline as a fallback.
            Stmt::Phaser {
                kind: PhaserKind::Check,
                body,
                bare,
                ..
            } => {
                let body = &*Self::phaser_scoped_body(body, *bare);
                // CHECK phasers run at compile time. If an error occurs inside
                // a CHECK phaser, Raku wraps it in X::Comp::BeginTime.
                self.compile_check_phaser(body, false, 0);
            }
            Stmt::Phaser {
                kind: PhaserKind::Begin,
                body,
                scope,
                bare,
                ..
            } => {
                let body = &*Self::phaser_scoped_body(body, *bare);
                // BEGIN runs at compile time; an error thrown inside it is wrapped
                // in X::Comp::BeginTime (same mechanism as CHECK — the
                // CheckPhaserStart/End opcodes raise the `check_phaser_depth`
                // counter, and a throw at depth > 0 is wrapped). The opcodes don't
                // touch the stack, so the body's value/side-effects are preserved.
                //
                // The application of a variable's traits, lifted to BEGIN time
                // by `begin_prologue::lift_unit_var_traits`, is no BEGIN block
                // the program wrote: rakudo raises an unknown trait or a
                // handler's own exception as it is, not as a BeginTime wrapper.
                if Self::is_var_trait_application(body) {
                    for s in body {
                        self.compile_stmt(s);
                    }
                } else {
                    self.compile_check_phaser(body, true, *scope);
                }
            }
            Stmt::Phaser {
                kind: kind @ (PhaserKind::Init | PhaserKind::Enter),
                body,
                bare,
                spans,
                ..
            } => {
                let marked;
                let body = if *kind == PhaserKind::Enter {
                    let at = Self::phaser_block_start(spans.as_deref());
                    marked = self.mark_phaser_state(body, *bare, false, at);
                    &marked
                } else {
                    body
                };
                let body = &*Self::phaser_scoped_body(body, *bare);
                // INIT runs at run start, ENTER on block entry — neither is a
                // compile-time phaser, so their errors are NOT X::Comp::BeginTime.
                // ENTER at top-level scope compiles inline (in sub/method/closure
                // bodies it is handled by BlockScope and filtered out before
                // reaching this match arm).
                for s in body {
                    self.compile_stmt_discarding_value(s);
                }
            }
            Stmt::Phaser {
                kind: PhaserKind::End,
                body,
                end_index,
                ..
            } => {
                // END: store body in stmt pool for deferred execution. The
                // source-order index rides along: it is what the VM matches
                // against the phaser slot `end_phasers` already installed
                // for this declaration.
                let end_stmt = Stmt::Phaser {
                    spans: Default::default(),
                    kind: PhaserKind::End,
                    body: body.clone(),
                    condition: None,
                    end_index: *end_index,
                    bare: false,
                    scope: 0,
                };
                let idx = self.code.add_stmt(end_stmt);
                let site_id = super::compile_session::mint();
                self.code.emit(OpCode::PhaserEnd { idx, site_id });
            }
            Stmt::Phaser {
                kind: kind @ (PhaserKind::Pre | PhaserKind::Post),
                body,
                condition,
                bare,
                ..
            } => {
                // Inline: compile the body, check its truthiness.
                let state_reset = self.emit_phaser_state_reset(body, *bare);
                for (i, inner) in body.iter().enumerate() {
                    if i == body.len() - 1 {
                        match inner {
                            Stmt::Expr(expr) => self.with_stmt_root(|c| c.compile_expr(expr)),
                            _ => {
                                self.compile_stmt(inner);
                                self.compile_expr(&Expr::Literal(crate::ast::Literal::TRUE));
                            }
                        }
                    } else {
                        self.compile_stmt(inner);
                    }
                }
                self.patch_nested_block_state_reset(state_reset);
                let condition_idx = self.phaser_condition_idx(condition.as_ref());
                self.code.emit(OpCode::CheckPhaser {
                    is_pre: matches!(kind, PhaserKind::Pre),
                    condition_idx,
                });
            }
            Stmt::Phaser { body, .. } => {
                // A phaser the block's loop runs from outside (`LAST`, `FIRST`,
                // `NEXT`, ...) is no part of this chunk, so nothing here would
                // capture the enclosing variables it names: probe-compile its
                // body and force the capture of each free variable, written ones
                // as written (#15473).
                let mut probe = super::Compiler::new();
                let probed = probe.compile_closure_body(&[], &[], body);
                let written: std::collections::HashSet<_> = probed
                    .free_var_writes
                    .iter()
                    .chain(probed.forced_free_var_writes.iter())
                    .chain(probed.free_var_container_writes.iter())
                    .copied()
                    .collect();
                let free: Vec<_> = probed
                    .free_var_syms
                    .iter()
                    .chain(probed.forced_free_var_syms.iter())
                    .copied()
                    .collect();
                for sym in free {
                    let name = sym.resolve();
                    if !self.local_map.contains_key(name.as_str()) {
                        self.note_forced_outer_scalar_capture(&name, written.contains(&sym));
                    }
                }
            }

            // --- SubDecl: delegate to interpreter AND compile body ---
            Stmt::SubDecl {
                is_export,
                name,
                name_expr,
                params,
                param_defs,
                return_type,
                signature_alternates,
                body,
                multi,
                is_rw,
                is_raw,
                scope,
                custom_traits,
                is_hidden_from_backtrace,
                spans,
                ..
            } => {
                // A routine declared in a nested block that does not hoist its
                // routines (a `while` body) is still that block's binding for
                // the closures created after it (`block_lexsubs.rs`).
                if self.decl_scope_depth > 0 {
                    self.note_block_lexsubs(std::slice::from_ref(stmt));
                }
                // A user-defined operator overrides even native `Int + Int`, so
                // it disables constant folding for the whole unit (ADR-0006
                // §2.1). A runtime-named sub (`sub ::($n)`) could be anything.
                self.note_operator_decl(name.as_str());
                if name_expr.is_some() {
                    self.fold_ctx.note_operator_decl();
                }
                // Reject overriding a reserved special-form operator
                // (`infix:<=>`, `infix:<:=>`, `infix:<::=>`, `infix:<~~>`,
                // `prefix:<|>`) — these are handled directly by the compiler and
                // cannot be user-defined (X::Syntax::Extension::SpecialForm).
                if let Some(err_val) = Self::check_special_form_override(name.as_str()) {
                    let idx = self.code.add_constant(err_val);
                    self.code.emit(OpCode::LoadConst(idx));
                    self.code.emit(OpCode::Die {
                        user_throw: false,
                        list_arg: false,
                    });
                    return;
                }
                // Validate placeholder conflicts for subs with implicit params
                if param_defs.is_empty()
                    && !params.is_empty()
                    && let Some(err_val) = self.check_placeholder_conflicts(params, body)
                {
                    let idx = self.code.add_constant(err_val);
                    self.code.emit(OpCode::LoadConst(idx));
                    self.code.emit(OpCode::Die {
                        user_throw: false,
                        list_arg: false,
                    });
                    return;
                }
                // Compile-time check: assignment to native-typed read-only
                // params (e.g. `sub foo(int $x) { $x = 42 }`) is an error.
                if let Some(err_val) =
                    Self::check_native_readonly_param_assignment(param_defs, body)
                {
                    let idx = self.code.add_constant(err_val);
                    self.code.emit(OpCode::LoadConst(idx));
                    self.code.emit(OpCode::Die {
                        user_throw: false,
                        list_arg: false,
                    });
                    return;
                }
                // The hoist pass registers its copy of a body-local declaration
                // as a lexical hoist; the in-sequence registration is the same
                // declaration and has to say so too, or registering it a second
                // time reports the *sibling* scope's routine of that name as a
                // redeclaration.
                let body_local =
                    self.in_lexical_scope && !self.lexical_dup_routines.contains(name.as_str());
                let mut pass = std::mem::take(&mut self.next_sub_decl_pass);
                pass.lexical_hoist |= body_local;
                pass.nested_scope |= self.decl_scope_depth > 0;
                let idx = self.add_sub_decl_plan(stmt, pass);
                self.code.emit(OpCode::RegisterDecl(idx));
                if name_expr.is_none() {
                    self.note_scope_sub(*name, *multi);
                }
                // Also compile the body to bytecode for VM-native dispatch. This
                // runs even for a runtime-resolved name (`sub ::($n) {...}`): the
                // compiled_fns key below is an internal lookup symbol keyed off
                // the parsed placeholder text plus package/arity/fingerprint, not
                // the eventual runtime name, so it stays reliable — the *routine*
                // registers under `resolved_name` at RegisterDecl time regardless
                // of what key its bytecode was filed under (ADR-0019 C6e-3c).
                let state_group = if *multi && !signature_alternates.is_empty() {
                    Some(format!(
                        "{}::{}",
                        name,
                        crate::ast::function_body_fingerprint(params, param_defs, body)
                    ))
                } else {
                    None
                };
                let name_str = name.resolve();
                // Extract deprecation info from custom_traits
                // The package around the routine or closure that declares the
                // sub, not that body's own scope key (`P::&f/1`).
                let declaring_package =
                    self.current_package.split("::&").next().unwrap_or_default();
                let deprecated_info = custom_traits.iter().find_map(|(t, arg)| {
                    if t == "DEPRECATED" && arg.is_some() {
                        // `is DEPRECATED($expr)`: the registered routine
                        // carries the message once the expression has run.
                        None
                    } else if t == "DEPRECATED" {
                        Some((
                            "Sub".to_string(),
                            name_str.clone(),
                            declaring_package.to_string(),
                            String::new(),
                        ))
                    } else {
                        t.strip_prefix("DEPRECATED:").map(|msg| {
                            (
                                "Sub".to_string(),
                                name_str.clone(),
                                declaring_package.to_string(),
                                msg.to_string(),
                            )
                        })
                    }
                });
                // An `our sub` outlives its declaring block via the package
                // registry; flag the body compile so its read/write lexical
                // captures are boxed + persisted (escaping_our_sub_captures).
                let prev_our = self.compiling_our_sub;
                self.compiling_our_sub = *scope == crate::ast::SubScope::Our;
                let mut compiled_routine_keys = Vec::new();
                let is_cached = custom_traits.iter().any(|(t, _)| t == "cached");
                self.next_body_outer_args =
                    spans.as_ref().map(|s| s.outer_args).unwrap_or_default();
                let outlives_block = self.holds_block_routines
                    || (*scope == crate::ast::SubScope::Our || *is_export)
                        && self.our_sub_outlives_block();
                let escapes_block = outlives_block || self.holds_hidden_lexsubs(*name);
                self.next_body_escapes_block = escapes_block;
                if let Some(key) = self.compile_sub_body_with_deprecation(
                    &name_str,
                    params,
                    param_defs,
                    return_type.as_ref(),
                    body,
                    *multi,
                    state_group.as_deref(),
                    *is_rw,
                    *is_raw,
                    is_cached,
                    *is_hidden_from_backtrace,
                    deprecated_info.clone(),
                ) {
                    compiled_routine_keys.push(key);
                }
                self.compiling_our_sub = prev_our;
                for (alt_params, alt_param_defs) in signature_alternates {
                    self.next_body_escapes_block = escapes_block;
                    if let Some(key) = self.compile_sub_body_with_deprecation(
                        &name_str,
                        alt_params,
                        alt_param_defs,
                        return_type.as_ref(),
                        body,
                        *multi,
                        state_group.as_deref(),
                        *is_rw,
                        *is_raw,
                        is_cached,
                        *is_hidden_from_backtrace,
                        deprecated_info.clone(),
                    ) {
                        compiled_routine_keys.push(key);
                    }
                }
                // ADR-19656: a later-declared routine's forward calls to this
                // name resolve to this body when it is the scope's one plain
                // `my sub` with a chunk.
                if name_expr.is_none() {
                    let plain = scope.is_lexical() && !*multi && signature_alternates.is_empty();
                    self.trir_forward_declare_sub(*name, plain, &compiled_routine_keys);
                }
                // Bake the DECLARING frame's compile-time slot for each free
                // variable of the compiled bodies, resolved from `local_map`
                // HERE — at the sub's own textual position, after the enclosing
                // scope's `my` declarations have been allocated. This is the
                // named-sub counterpart of the bake `add_closure_code_baked`
                // does for a closure, and ADR-0024's capture uses it instead of
                // a by-name search over `code.locals`, which under shadow slots
                // cannot tell one declaring scope's `$a` from another's.
                let free_var_decl_slots = self.bake_sub_decl_free_var_slots(&compiled_routine_keys);
                // #10960: bound this frame's env-sync set by what the bodies
                // actually read by name, instead of every local.
                let mut env_sync_plans = vec![idx];
                // mutsu#9111: a sub declared inside a routine binds its free
                // variables per activation of the routine. That holds for an
                // `our` sub and a `multi` candidate too: both are one static
                // code object whose outer is the latest activation.
                let lexsub_free_aliases = if name_expr.is_none() {
                    let fp = self.code.sub_decl_plan_fingerprint(idx);
                    self.alloc_lexsub_free_aliases(
                        &name_str,
                        fp,
                        &compiled_routine_keys,
                        outlives_block,
                        escapes_block,
                    )
                } else {
                    Vec::new()
                };
                // ADR-18244 stage B (#18274): each body reads its aliased free
                // variables through a slot of its own frame, filled from the
                // alias on the first read of a call.
                self.assign_lexsub_free_slots(&compiled_routine_keys, &lexsub_free_aliases);
                // The same for a mainline or bare-block sub, whose free
                // variables are its ADR-0024 captures.
                if name_expr.is_none() && lexsub_free_aliases.is_empty() {
                    self.assign_mainline_free_slots(&compiled_routine_keys, &free_var_decl_slots);
                }
                // The hoist pass registered this same declaration from a plan of
                // its own, which never sees the compiled bodies. Hand them over,
                // so a `multi` candidate installed by the hoisted registration
                // carries the plan's bytecode too.
                // Paired by the declaration as written (`sub_decl_site_key`),
                // not by the plans' fingerprints, which differ when this
                // compile resolved a type alias the hoist pass could not see.
                if let Some(key) = Self::sub_decl_site_key(stmt)
                    && let Some(pos) = self
                        .hoisted_sub_plans
                        .iter()
                        .position(|(n, k, ..)| *n == *name && *k == key)
                {
                    let (_, _, hoisted_idx, at_entry) = self.hoisted_sub_plans.remove(pos);
                    // An `our sub` of a nested block has a plan ahead of the
                    // unit, and may have one at the entry of its block.
                    let entered = at_entry
                        || self
                            .hoisted_sub_plans
                            .iter()
                            .any(|(n, k, _, at_entry)| *at_entry && *n == *name && *k == key);
                    self.code.set_sub_decl_entered(idx, entered);
                    if self.code.sub_decl_plan_fingerprint(hoisted_idx)
                        != self.code.sub_decl_plan_fingerprint(idx)
                    {
                        self.code.set_sub_decl_hoisted_twin(idx, hoisted_idx);
                    }
                    // Both take the code compiled here.
                    let is_entry = |plan: &(Symbol, u64, u32, bool)| {
                        plan.3 && plan.0 == *name && plan.1 == key
                    };
                    let at_block = self.hoisted_sub_plans.iter().find(|plan| is_entry(plan));
                    let at_block = at_block.map(|plan| plan.2).filter(|_| !at_entry);
                    for plan in std::iter::once(hoisted_idx).chain(at_block) {
                        env_sync_plans.push(plan);
                        self.code.set_sub_decl_compiled_routine_keys(
                            plan,
                            compiled_routine_keys.clone(),
                        );
                        self.code
                            .set_sub_decl_free_var_decl_slots(plan, free_var_decl_slots.clone());
                        let seeds = self.own_scope_decl_slots(&free_var_decl_slots, false);
                        self.code.set_sub_decl_hoist_seed_slots(plan, seeds);
                        self.code
                            .set_sub_decl_lexsub_free_aliases(plan, lexsub_free_aliases.clone());
                    }
                }
                if name_expr.is_none() {
                    self.note_sub_decl_env_sync(
                        &env_sync_plans,
                        &compiled_routine_keys,
                        1 + signature_alternates.len(),
                    );
                }
                let around = self.variables_around_package(&compiled_routine_keys);
                self.code.set_sub_decl_variables_around_package(idx, around);
                self.code
                    .set_sub_decl_compiled_routine_keys(idx, compiled_routine_keys);
                let own_scope_slots = self.own_scope_decl_slots(&free_var_decl_slots, true);
                self.code
                    .set_sub_decl_own_scope_decl_slots(idx, own_scope_slots);
                self.code
                    .set_sub_decl_free_var_decl_slots(idx, free_var_decl_slots);
                self.code
                    .set_sub_decl_lexsub_free_aliases(idx, lexsub_free_aliases);
                if name_expr.is_none() {
                    self.note_static_view_plans(&env_sync_plans);
                }
            }
            Stmt::MethodDecl {
                name,
                name_expr,
                params,
                param_defs,
                body,
                multi,
                is_rw,
                is_raw,
                is_export,
                export_tags,
                custom_traits,
                is_hidden_from_backtrace,
                return_type,
                is_submethod,
                is_my,
                is_our,
                ..
            } => {
                // ADR-19656: a method's `&name` is not a body a forward sub
                // call links to.
                if name_expr.is_none() {
                    self.trir_forward_declare(*name, None);
                }
                // Top-level/package method declarations should still produce callable
                // code objects (&name), so lower them through sub registration.
                //
                // The lowering is to a `SubDecl`, so the declarator has to ride
                // along on the plan's `DeclPass` or it is lost here -- which is
                // what made `my method foo` and `my submethod foo` both
                // register as a plain `Sub`.
                let declarator = if *is_submethod {
                    crate::ast::RoutineDeclarator::Submethod
                } else {
                    crate::ast::RoutineDeclarator::Method
                };
                // The registered signature has to match what the BODY is
                // compiled against, a few lines below: `method_params` prepends
                // `self`, so a plan carrying only the declared parameters is a
                // slot short and `&name` has no invocant to bind -- a body that
                // mentions `self` then dies with "Variable '$self' is not
                // declared", and `.arity` / `.signature` are short by one.
                //
                // `method_sub_form_params` is the same rule a class body's
                // `our method` already registers its sub form with, so both
                // paths agree on what a named method value's signature is.
                //
                // Only the `my` / `our` spellings. A bare `method foo { }` at
                // unit or inner scope is `===SORRY!===` in rakudo, so it has no
                // reference signature to match -- and mutsu accepts it, with
                // `t/oo/method/nested-method-captured-writeback-coherence.t`
                // calling one with no arguments. Prepending an invocant there
                // would only break a spelling this ticket has no baseline for.
                //
                // Either way it takes the implicit `*%_` of every method.
                let is_lexical = *is_my || *is_our || *is_submethod;
                let effective_param_defs = if is_lexical && !(params.len() > param_defs.len()) {
                    crate::method_signature_shared::effective_method_param_defs(param_defs, false)
                } else {
                    param_defs.clone()
                };
                let param_defs = &effective_param_defs;
                let mut params = params.clone();
                if param_defs.len() > params.len() {
                    params.extend(param_defs.last().map(|def| def.name.clone()));
                }
                let with_self = is_lexical
                    .then(|| crate::compile_shared::body_with_self(param_defs, body))
                    .flatten();
                let body = with_self.as_ref().unwrap_or(body);
                let (sub_params, mut sub_param_defs) = if is_lexical {
                    crate::compile_shared::method_sub_form_params(&params, param_defs)
                } else {
                    (params.clone(), param_defs.clone())
                };
                // That helper builds a SUB form, whose point is that the
                // invocant becomes an ordinary first positional. A named
                // `my method` is a `Method`, so its leading parameter is a real
                // invocant: rakudo renders `&m.signature` as `(Mu $:: $x, *%_)`,
                // which is the shape a class-body method already reports here.
                // Binding is unchanged either way -- an invocant binds the first
                // positional too.
                if let Some(first) = sub_param_defs.first_mut()
                    && first.name == "self"
                    && !first.is_invocant
                {
                    first.is_invocant = true;
                }
                let lowered = Stmt::SubDecl {
                    is_hidden_from_backtrace: *is_hidden_from_backtrace,
                    spans: Default::default(),
                    name: *name,
                    name_expr: name_expr.clone(),
                    params: sub_params,
                    param_defs: sub_param_defs,
                    return_type: return_type.clone(),
                    associativity: None,
                    precedence_trait: None,
                    signature_alternates: Vec::new(),
                    body: body.clone(),
                    multi: *multi,
                    is_rw: *is_rw,
                    is_raw: *is_raw,
                    is_export: *is_export,
                    export_tags: export_tags.clone(),
                    is_test_assertion: false,
                    supersede: false,
                    scope: if *is_our {
                        crate::ast::SubScope::Our
                    } else {
                        crate::ast::SubScope::My
                    },
                    custom_traits: custom_traits.clone(),
                };
                let pass = crate::ast::DeclPass {
                    declarator,
                    ..Default::default()
                };
                let idx = self.add_sub_decl_plan(&lowered, pass);
                self.code.emit(OpCode::RegisterDecl(idx));
                if name_expr.is_none() {
                    let mut method_params: Vec<String> = vec![
                        "self".to_string(),
                        "__ANON_STATE#".to_string(),
                        "?CLASS".to_string(),
                        "?ROLE".to_string(),
                    ];
                    method_params.extend(params.iter().cloned());
                    let compiled_routine_keys = self
                        .compile_sub_body(
                            name.as_str(),
                            &method_params,
                            param_defs,
                            return_type.as_ref(),
                            body,
                            *multi,
                            None,
                            *is_rw,
                            *is_raw,
                            false,
                            false,
                        )
                        .into_iter()
                        .collect();
                    self.code
                        .set_sub_decl_compiled_routine_keys(idx, compiled_routine_keys);
                }
            }
            Stmt::TokenDecl { body, params, .. } | Stmt::RuleDecl { body, params, .. } => {
                // ADR-19656: a token's `&name` is not a sub body either.
                if let Stmt::TokenDecl { name, .. } | Stmt::RuleDecl { name, .. } = stmt {
                    self.trir_forward_declare(*name, None);
                }
                // A block's `my token` is that block's `&name` binding for the
                // closures created after it, as a block's `sub` is (#21762).
                if self.decl_scope_depth > 0 {
                    self.note_block_lexsubs(std::slice::from_ref(stmt));
                }
                if let Stmt::TokenDecl {
                    name, is_my: true, ..
                }
                | Stmt::RuleDecl {
                    name, is_my: true, ..
                } = stmt
                {
                    self.note_scope_rule(*name);
                }
                let mut captures = self.token_decl_regex_captures(body);
                // A recursive rule's `<name>` is the rule being declared, and a
                // parameter is the rule's own: neither is a name of a scope
                // around it.
                if let Stmt::TokenDecl { name, .. } | Stmt::RuleDecl { name, .. } = stmt {
                    captures = Self::without_own_names(captures, *name, params);
                }
                if let Some(captures) = &captures {
                    self.note_token_reads(captures);
                    self.note_regex_lexsubs(captures);
                }
                let qq_thunks = self.compile_token_decl_qq_thunks(params, body);
                if !qq_thunks.is_empty() {
                    let mut all = captures.as_deref().cloned().unwrap_or_default();
                    all.extend(qq_thunks);
                    captures = Some(std::sync::Arc::new(all));
                }
                let visible = self.locals_named_in_rule(body);
                let idx =
                    self.code
                        .add_token_decl_plan(stmt, self.last_source_line, captures, visible);
                if let Stmt::TokenDecl { name, .. } | Stmt::RuleDecl { name, .. } = stmt
                    && self.is_scope_rule(*name)
                {
                    self.code.mark_scoped_token_decl();
                }
                self.code.emit(OpCode::RegisterDecl(idx));
            }
            Stmt::ProtoDecl { .. } => {
                // A `proto` its scope's entry registered (`hoist_protos`) is
                // not registered again here: that would clear the candidates
                // registered since.
                if !self.take_hoisted_proto(stmt) {
                    self.compile_proto_decl(stmt);
                }
            }
            Stmt::ProtoToken {
                name, param_defs, ..
            } => {
                let idx = self.code.add_proto_token_decl_plan(*name, param_defs);
                self.code.emit(OpCode::RegisterDecl(idx));
            }
            Stmt::Use { module, arg, .. } if module == "lib" && arg.is_some() => {
                if let Some(expr) = arg {
                    self.compile_expr(expr);
                    self.code.emit(OpCode::UseLibPath);
                }
            }
            Stmt::Use { module, arg, .. } if module == "lib" && arg.is_none() => {}
            Stmt::Use { module, arg, .. } if module == "dynamic-scope" => {
                self.apply_dynamic_scope_pragma(arg.as_ref());
            }
            Stmt::Use { module, arg, .. } if module == "newline" => {
                if let Some(expr) = arg {
                    self.compile_expr(expr);
                    let name_idx = self
                        .code
                        .add_constant(Value::str_from("__mutsu_set_newline"));
                    self.code.emit(OpCode::CallFunc {
                        name_idx,
                        arity: 1,
                        arg_sources_idx: None,
                        literal_native_args: 0,
                        static_arg_types: crate::opcode::StaticArgTypes::NONE,
                    });
                    self.code.emit(OpCode::SinkPop(false, true));
                }
            }
            Stmt::Use { module, arg, .. } if module == "variables" => {
                // `use variables :D/:U/:_` is lexical and purely compile-time:
                // it rewrites the constraint of every typed declaration that
                // follows in this scope (`Compiler::variables_pragma`). It
                // emits nothing — a runtime flag would be dynamic, leaking
                // into every routine called from here (#9990).
                self.apply_variables_pragma_stmt(arg.as_ref());
            }
            Stmt::Use { module, arg, .. } if module == "attributes" => {
                // `use attributes :D/:U/:_` pragma — emit a SetPragma opcode
                if let Some(arg_expr) = arg {
                    self.compile_expr(arg_expr);
                } else {
                    let nil_idx = self.code.add_constant(Value::NIL);
                    self.code.emit(OpCode::LoadConst(nil_idx));
                }
                let name_idx = self.code.add_constant(Value::str("attributes".to_string()));
                self.code.emit(OpCode::SetPragma(name_idx));
            }
            // `use experimental :pack` lets this file call `pack` / `unpack`
            // (#13346), and the other two let the code it gives to `EVAL` use
            // the trait: recorded when the `use` runs, see `experimental_pragma`.
            Stmt::Use { module, tags, .. }
                if module == "experimental"
                    && tags.iter().any(|t| {
                        matches!(
                            t.as_str(),
                            "pack" | "cached" | crate::ast::will_complain::TAG
                        )
                    }) =>
            {
                let name_idx = self.code.add_constant(Value::str(module.clone()));
                let entries = tags.iter().cloned().map(Value::str).collect::<Vec<Value>>();
                let tags_idx = Some(self.code.add_constant(Value::array(entries)));
                self.code.emit(OpCode::UseModule {
                    name_idx,
                    tags_idx,
                    arg_count: 0,
                    lexical_set_idx: None,
                    site: 0,
                });
            }
            // The parser put the language version in effect; nothing runs.
            Stmt::LanguageVersion { .. } => {}
            Stmt::Use { module, .. }
                if module == "customtrait"
                    || module == "isms"
                    || module == "nqp"
                    || module == "soft"
                    // `use worries` only toggles parse-time warnings, which
                    // the parser already applied.
                    || module == "worries"
                    // `use trace` is applied by the parser too: it emits a
                    // `Stmt::Trace` ahead of every statement it governs.
                    || module == "trace"
                    || module == "oo"
                    || module == "class"
                    // `use experimental :pack/:cached/:macros/...` enables
                    // experimental features that mutsu provides unconditionally
                    // (e.g. pack/unpack), so the pragma is a compile-time no-op.
                    || module == "experimental" => {}
            // `use Foo:from<NQP>;` — an NQP-language compunit (NQPHLL,
            // QAST, ...). mutsu has no NQP compunit repository: its `nqp::`
            // ops are native and there is nothing to load, so the `use` is a
            // no-op rather than a hard "Could not find" failure that would
            // abort the rest of the importing module's mainline. Any symbol
            // the NQP module would have provided stays undeclared, which is
            // the honest outcome — the alternative (failing the load) loses
            // every declaration that follows it.
            Stmt::Use { tags, arg, .. }
                if tags.len() == 1
                    && tags[0] == "from"
                    && matches!(arg, Some(Expr::Literal(v))
                        if matches!(v.view(), crate::ast::LitView::Str(s) if s == "NQP")) => {}
            Stmt::Use { module, .. } if module == "MONKEY-TYPING" || module == "MONKEY" => {
                let name_idx = self.code.add_constant(Value::str(module.clone()));
                self.code.emit(OpCode::UseModule {
                    name_idx,
                    tags_idx: None,
                    arg_count: 0,
                    lexical_set_idx: None,
                    site: 0,
                });
            }
            Stmt::Use {
                module, tags, arg, ..
            } if module == "Test::More" => {
                if tags.is_empty() && arg.as_ref().is_some_and(Expr::is_empty_import_list) {
                    // Test::More is backed by mutsu's native Test provider;
                    // preserve that compatibility mapping while suppressing
                    // the provider's exports.
                    let name_idx = self.code.add_constant(Value::str_from("Test"));
                    self.code.emit(OpCode::NeedModule(name_idx));
                } else {
                    self.compile_test_more_use(arg);
                }
            }
            Stmt::Use {
                module, tags, arg, ..
            } if module == "Test" || module.starts_with("Test::") => {
                // Below the unit's top level its routines bind in the enclosing
                // block, like any module's (ADR-8751).
                let lexical_set_idx = self
                    .open_lexical_use_set(stmt)
                    .map(|id| self.code.add_constant(Value::str(id.resolve())));
                let name_idx = self.code.add_constant(Value::str(module.clone()));
                if tags.is_empty() && arg.as_ref().is_some_and(Expr::is_empty_import_list) {
                    self.code.emit(OpCode::NeedModule(name_idx));
                } else {
                    let tags_idx = if tags.is_empty() {
                        None
                    } else {
                        let entries = tags.iter().cloned().map(Value::str).collect::<Vec<Value>>();
                        Some(self.code.add_constant(Value::array(entries)))
                    };
                    // A `Test::*` module is still an ordinary compunit when one
                    // is on the search path (`use Test::When <smoke>`), so its
                    // `sub EXPORT` must see the `use` arguments.
                    let arg_count = self.compile_use_export_args(arg.as_ref());
                    self.code.emit(OpCode::UseModule {
                        name_idx,
                        tags_idx,
                        arg_count,
                        lexical_set_idx,
                        site: 0,
                    });
                }
            }
            Stmt::Use {
                module,
                tags,
                condition,
                arg,
                site,
                ..
            } => {
                // #9521: mirror `use fatal`'s effect at compile time, so a
                // sub/method compiled from this point on in the same lexical
                // scope can record that it was declared under it (see
                // `Compiler::fatal_pragma_active`'s doc comment). Restoring
                // this on block exit is `compile_block_construct`'s job,
                // matching the runtime `ImportScope` region.
                if module == "fatal" {
                    if self.fatal_pragma_cancelled {
                        return;
                    }
                    self.fatal_pragma_active = true;
                }
                // A module `use`d here may export operators
                // (`multi infix:<...> is export`). Because mutsu loads modules
                // at *runtime*, the compiler cannot see those exports while
                // compiling the consuming unit, so a literal-only expression
                // like `64 ** ⅓` after `use Rat::Power` would otherwise be
                // folded against the *core* operator before the module's
                // override is installed (ADR-0006 known gap). Treat a real
                // module import like an inline operator declaration: if the
                // unit folded any literal operator expression, the unit-level
                // compile recompiles it with folding off. Only units that both
                // import a module and fold a literal operator pay this (the
                // `folded` flag is set solely by operator literal folds), so
                // constant inlining in the common case is unaffected. Pragmas
                // (`v6`, `strict`, `nqp`, ...) are matched by earlier arms and
                // never reach here, so they keep folding.
                self.fold_ctx.note_operator_decl();
                // Raku's `use` is BEGIN-time. Record the module so the unit-level
                // pass can hoist the *load* of a `use` nested in a block ahead of
                // the mainline, leaving this in-position import where Raku scopes
                // it (GH-8201, `compiler::begin_use`).
                if let Some(name) = super::begin_use::preloadable_module_name(
                    module,
                    tags,
                    condition.as_deref(),
                    arg.as_ref(),
                ) {
                    self.unit_use_ctx.note_use(name);
                }
                // `use X` declares the package `X` in this scope: a bareword `X`
                // after it names that package, not a sigilless `\X` of an
                // outer scope (#15806). Only where such a binding is visible
                // does it need to say so; every other `X` keeps `GetBareWord`.
                if condition.is_none()
                    && !module.contains("::")
                    && (self.names_sigilless_binding(module) || self.in_eval_unit)
                {
                    self.use_declared_names.insert(module.clone());
                }
                // A `use` below the unit's top level binds its routines in the
                // enclosing block (ADR-8751): the call sites the block encloses
                // read them from its lexical import set.
                let lexical_set_id = self.open_lexical_use_set(stmt);
                let lexical_set_idx =
                    lexical_set_id.map(|id| self.code.add_constant(Value::str(id.resolve())));
                let name_idx = self.code.add_constant(Value::str(module.clone()));
                let entries = tags.iter().cloned().map(Value::str).collect::<Vec<Value>>();
                let tags_idx = if entries.is_empty() {
                    None
                } else {
                    Some(self.code.add_constant(Value::array(entries)))
                };
                let empty_import =
                    tags.is_empty() && arg.as_ref().is_some_and(Expr::is_empty_import_list);
                // `use Foo:if(EXPR)` (the `if` pragma): load the module only when
                // EXPR is true at runtime, evaluated here so platform-conditional
                // imports (`use Foo:if($*DISTRO.is-win)`) pick the right branch.
                if let Some(cond) = condition {
                    self.compile_expr(cond);
                    let skip = self.code.emit(OpCode::JumpIfFalse(0));
                    if empty_import {
                        self.code.emit(OpCode::NeedModule(name_idx));
                    } else {
                        let arg_count = self.compile_use_export_args(arg.as_ref());
                        self.code.emit(OpCode::UseModule {
                            name_idx,
                            tags_idx,
                            arg_count,
                            lexical_set_idx,
                            site: *site,
                        });
                    }
                    self.code.patch_jump(skip);
                } else if empty_import {
                    // An explicit empty import list is a load-only use. Do
                    // not evaluate the empty AST expression: it is syntax,
                    // not an argument to the module's EXPORT routine.
                    self.code.emit(OpCode::NeedModule(name_idx));
                } else {
                    let arg_count = self.compile_use_export_args(arg.as_ref());
                    self.code.emit(OpCode::UseModule {
                        name_idx,
                        tags_idx,
                        arg_count,
                        lexical_set_idx,
                        site: *site,
                    });
                    // The variables it imports are the block's own bindings
                    // (ADR-8751).
                    if let Some(set_idx) = lexical_set_idx
                        && let Some(set_id) = lexical_set_id
                        && arg.is_none()
                        && set_id
                            .resolve()
                            .contains(crate::lexical_import_marks::BLOCK_VARS_MARK)
                    {
                        self.bind_block_imported_vars(module, tags, set_id, set_idx);
                    }
                }
            }
            Stmt::Import { module, tags, arg } => {
                // The arguments are evaluated at compile time, as the
                // statement is, and reach nothing.
                if let Some(arg) = arg {
                    self.compile_expr(&Expr::PhaserExpr {
                        kind: crate::ast::PhaserKind::Begin,
                        body: vec![Stmt::Expr(arg.clone())],
                    });
                    self.code.emit(OpCode::Pop);
                }
                let name_idx = self.code.add_constant(Value::str(module.clone()));
                let tags_idx = if tags.is_empty() {
                    None
                } else {
                    let entries = tags.iter().cloned().map(Value::str).collect::<Vec<Value>>();
                    Some(self.code.add_constant(Value::array(entries)))
                };
                self.code.emit(OpCode::ImportModule {
                    name_idx,
                    tags_idx,
                    names_only: arg.is_some() && tags.is_empty(),
                });
            }
            Stmt::No { module, .. } => {
                if module == "fatal" {
                    self.fatal_pragma_active = false;
                }
                let name_idx = self.code.add_constant(Value::str(module.clone()));
                self.code.emit(OpCode::NoModule(name_idx));
            }
            Stmt::Need { module } => {
                self.unit_use_ctx.note_use(module);
                let name_idx = self.code.add_constant(Value::str(module.clone()));
                self.code.emit(OpCode::NeedModule(name_idx));
            }
            Stmt::EnumDecl {
                name,
                variants,
                is_my,
                ..
            } => {
                // A `my enum` binds its type name AND every variant name lexically
                // in this block, exactly like a `my` variable — so record them as
                // the block's own declarations. That is what makes them survive
                // into a `whenever` callback of the enclosing `supply { … }` body
                // (they are installed with overwrite as `authoritative_captures`)
                // instead of losing to a same-named outer binding when the callback
                // runs from the emitting thread's env: `supply { my enum E
                // <StatusLine Header Body>; whenever … { … Header … } }` resolved
                // `Header` to a file-scope `class …::Header` alias. It also stops
                // the binding leaking back to the caller on block exit, which is
                // what the same set already does for `my $x`.
                //
                // The bare variant names of a package-scoped (`our`, the default)
                // enum are lexical too: rakudo installs `Pkg::E::v` in the package
                // but the short `v` only in the declaring block, so they get the
                // same treatment. The type name of such an enum is a package
                // symbol and is left alone.
                let values = variants.iter().map(|(value, _)| value.clone()).collect();
                if !self.claim_type_name(name.as_str(), TypeDeclKind::Enum(values)) {
                    return;
                }
                if *is_my && !name.as_str().is_empty() {
                    self.code.my_declared_sym.insert(*name);
                    self.code.my_declared_enum_sym.insert(*name);
                    self.record_scope_type_decl(stmt);
                    // A unit-level routine called from the block keeps
                    // resolving the spelling to the unit's type (#23541).
                    // A closure reads the block's type (#17711).
                    self.note_block_lexical_type(*name);
                    self.record_block_lexical_type_decl(*name);
                    self.shadow_constant_with_enum_or_subset(name.as_str());
                } else {
                    self.shadow_term_with_type(name.as_str(), false);
                }
                for (variant, _) in variants {
                    let sym = Symbol::intern(variant);
                    // Bound under a key of its own: `$v` beside the key `v`
                    // is another symbol, maybe a variable further out.
                    self.code.my_declared_sym.insert(Symbol::intern(&format!(
                        "{}{variant}",
                        crate::meta_ns::ENUM_BARE_PREFIX
                    )));
                    self.code.my_declared_enum_sym.insert(sym);
                    self.hide_term(variant);
                    self.record_block_enum_key_decl(variant);
                    if let Some(frame) = self.local_scopes.last_mut() {
                        std::rc::Rc::make_mut(frame).reach_enum_key(variant);
                    }
                }
                let idx = self.code.add_stmt(self.with_known_enum_values(stmt));
                let scope = self.lexical_scope_number();
                // The body of a type or a package runs in its own package, a
                // role's in that of the type that composes it.
                let in_routine = self.lexically_in_method || self.current_package.contains("::&");
                let package = (*is_my && in_routine && !self.in_role_body).then(|| {
                    let package = self.runtime_current_package().to_string();
                    self.code.add_constant(Value::str(package))
                });
                self.code.emit(OpCode::RegisterEnum {
                    idx,
                    scope,
                    package: package.unwrap_or(u32::MAX),
                });
                self.emit_enum_traits(stmt, None);
            }
            Stmt::ClassDecl { body, .. } if self.emit_block_placeholder_die(body) => {}
            Stmt::ClassDecl {
                name,
                name_expr,
                body,
                is_lexical,
                marks,
                ..
            } => {
                // Declaring the same class name twice in one lexical scope is an
                // X::Redeclaration ("Redeclaration of symbol 'A'"), matching Raku's
                // compile-time check. A stub (`class A {...}`) followed by its real
                // definition is NOT a redeclaration (the stub carries no full body),
                // and a same-named class in an inner block shadows rather than
                // redeclares (the current-scope set is reset on block entry).
                // An `anon class NAME { ... }` installs no symbol at all, so it
                // neither claims the name nor collides with a previous claim.
                // The parser mints a globally-unique `__ANON_CLASS_<n>__` for a
                // nameless `class :: { ... }` / `class { ... }` declaration; it can
                // never be a real redeclaration, but an expression that compiles
                // its operand more than once (`class :: {...}.new xx 2`, Test::Selector)
                // reaches this site twice in one scope.
                if !self.check_body_lexical_methods(body) {
                    return;
                }
                let is_anon_decl = marks.anon || name.as_str().starts_with("__ANON_CLASS_");
                if !is_anon_decl && !Self::is_stub_class_body(body) {
                    let cname = name.resolve();
                    // Package blocks share this compiler scope, so key the
                    // declaration by the same package-qualified name that
                    // RegisterClass uses. Otherwise `module A1 { class N::C {} }`
                    // and `module A2 { class N::C {} }` both occupy the bare
                    // `N::C` key and the second declaration is rejected.
                    let redeclaration_key = if let Some(absolute) = cname.strip_prefix("GLOBAL::") {
                        absolute.to_string()
                    } else if self.current_package == "GLOBAL" {
                        cname.clone()
                    } else {
                        format!("{}::{}", self.current_package, cname)
                    };
                    let already_declared =
                        self.class_names_current_scope.contains(&redeclaration_key);
                    let already_lexical = self
                        .lexical_class_names_current_scope
                        .contains(&redeclaration_key);
                    let may_shadow_outer_package_class = *is_lexical
                        && !cname.contains("::")
                        && self.current_package != "GLOBAL"
                        && !already_lexical
                        && self
                            .qualified_class_names_current_scope
                            .contains(&redeclaration_key);
                    if already_declared && !may_shadow_outer_package_class {
                        self.emit_redeclaration(cname.rsplit("::").next().unwrap_or(&cname));
                        return;
                    }
                    // `class ::(cname) {}` is not named until it runs.
                    if name_expr.is_none() && !self.claim_type_name(&cname, TypeDeclKind::Class) {
                        return;
                    }
                    self.augmentable_types
                        .insert(redeclaration_key.clone(), Self::body_types(body));
                    self.class_names_current_scope
                        .insert(redeclaration_key.clone());
                    if *is_lexical {
                        self.lexical_class_names_current_scope
                            .insert(redeclaration_key.clone());
                    }
                    if cname.contains("::") {
                        self.qualified_class_names_current_scope
                            .insert(redeclaration_key);
                    }
                }
                // A method installed by RegisterClass outlives this frame and has
                // no closure-creation op, so a frame lexical it writes is boxed
                // in a declaration-site cell. Those captures are harvested
                // inside `add_class_decl_plan`'s own method-body compile pass,
                // not by a separate analysis compile here.
                // Pre-qualify the class name when compiling inside a
                // `unit module`/`unit class` body so that the runtime
                // registers it under the correct nested package
                // (e.g. `class D` inside `unit module A::B` → `A::B::D`).
                self.shadow_term_with_type(name.as_str(), *is_lexical);
                if *is_lexical {
                    self.lexical_types_in_scope.insert(name.resolve());
                    self.note_block_lexical_type(*name);
                    self.record_block_lexical_type_decl(*name);
                }
                self.record_scope_type_decl(stmt);
                let stmt = self.qualify_decl_name(stmt);
                // ADR-17639 D2: a routine's class body with a simple per-entry
                // part runs that part as statements of the routine.
                let inline = self.split_inline_class_body(&stmt);
                let stmt = match &inline {
                    Some(split) => {
                        self.declare_inline_class_body_lexicals(&split.per_entry);
                        &split.decl
                    }
                    None => &stmt,
                };
                let idx = self.add_class_decl_plan(stmt, Default::default());
                if let (Some(split), Some(plan)) = (&inline, self.code.class_decl_plans.last_mut())
                {
                    plan.inline_lexicals = split.lexicals();
                }
                self.code.emit(OpCode::RegisterDecl(idx));
                // #10999: bound this frame's env-sync set by what the class
                // registration actually reads by name, instead of every local.
                self.note_class_decl_env_sync(idx);
                if let Some(split) = &inline {
                    self.compile_inline_class_body(&split.decl, &split.per_entry);
                }
            }
            Stmt::AugmentClass { name, body, .. } => {
                if !self.check_augment_types(name.as_str(), body) {
                    return;
                }
                let site_id = self.augment_site_id(name.as_str(), body);
                let installed = Self::with_expression_methods(stmt).unwrap_or_else(|| stmt.clone());
                // The added methods write this frame's lexicals by name (#19795).
                if let Stmt::AugmentClass { body, .. } = &installed {
                    self.note_augment_method_captures(name.as_str(), body);
                }
                let idx = self.code.add_stmt(installed);
                self.code.emit(OpCode::AugmentClass {
                    idx,
                    site_id,
                    lexical_import_chain: self.lexical_import_chain.clone().into(),
                });
            }
            // ADR-0048 D7/Phase 5, VALUE half: NOT implemented — a role body
            // carrying a stray placeholder is still rejected here, where raku
            // accepts it. The *scope* half did land (see the `RoleDecl` arm of
            // `placeholder_body_kind`): a role body is a placeholder boundary
            // now, so `{ role R { $^c } }.arity` is 0 as in raku instead of
            // leaking `$^c` onto the enclosing block. Supplying the `Mu` raku
            // supplies needs plumbing this arm cannot reach: a role body is
            // registered as a plan whose `Plain` statements are each recompiled
            // *individually* at composition (`DeferredBodyOp` →
            // `run_role_body_for_composition` → `run_block_raw`), so a `my $^c
            // = Mu` prepended to the body compiles as its own unit and neither
            // binds the later statements' `$^c` nor stops `compile_unit`'s
            // `is_mainline` placeholder check from firing on them. See
            // role-body-placeholder-mu-supply (#7550).
            Stmt::RoleDecl { body, .. } if self.emit_block_placeholder_die(body) => {}
            Stmt::RoleDecl {
                name,
                is_lexical,
                body,
                ..
            } => {
                if !Self::is_stub_class_body(body)
                    && !self.claim_type_name(name.as_str(), TypeDeclKind::Role)
                    || !self.check_body_lexical_methods(body)
                {
                    return;
                }
                self.shadow_term_with_type(name.as_str(), *is_lexical);
                if *is_lexical {
                    self.lexical_types_in_scope.insert(name.resolve());
                    self.note_block_lexical_type(*name);
                    self.record_block_lexical_type_decl(*name);
                }
                // Same as RegisterClass above: a role method has no creation op,
                // and `add_role_decl_plan`'s method-body compile pass harvests
                // the lexicals its methods write.
                self.record_scope_type_decl(stmt);
                let stmt = self.qualify_decl_name(stmt);
                let idx = self.add_role_decl_plan(&stmt, Default::default());
                self.code.emit(OpCode::RegisterDecl(idx));
                // #11078: the role twin of the class arm's env-sync bound.
                self.note_role_decl_env_sync(idx);
            }
            Stmt::SubsetDecl { .. } => self.compile_subset_decl(stmt, false),
            Stmt::Whenever {
                supply,
                params,
                param_defs,
                body,
            } => self.compile_whenever(supply, params, param_defs, body),
            Stmt::Let {
                name,
                value,
                is_temp,
                undefine_first,
                ..
            } => {
                if self.compile_let_element(stmt).is_some() {
                    return;
                }
                // Temporizing a never-declared dynamic variable (`temp $*foo`)
                // throws X::Dynamic::NotFound — you can only `temp`/`let` a variable
                // that is already in scope. Emit the guard before the save (a no-op
                // for non-dynamic names and for an already-declared dynamic).
                self.maybe_emit_dynamic_var_check(name);
                // A native variable is no container, and neither is a routine.
                if self.is_native_scalar(name) || self.code_name_is_routine(name) {
                    self.compile_stmt(&crate::ast::temporize::no_container(
                        crate::ast::temporize::variable_expr(name),
                        *is_temp,
                    ));
                    return;
                }
                // What the save puts back must reach the variable of a scope
                // further out.
                self.share_code_variable(name);
                // If undefine_first is set, assign Nil to the variable before saving.
                // This makes LetSave capture the undefined state, so on scope exit
                // the variable is restored to undefined (and its default value applies).
                if *undefine_first {
                    self.compile_expr(&Expr::Literal(crate::ast::Literal::NIL));
                    self.emit_set_named_var(name);
                }
                // Emit LetSave: saves current value of the variable
                let name_idx = self.variable_name_constant(name);
                // Bake the scalar's slot for the scope-exit restore (§1.4/§1.5).
                let slot = self.local_map.get(name).copied().or_else(|| {
                    // An ATTRIBUTE read or written in a method body lives in a
                    // local slot of that body (`emit_set_named_var`), and the
                    // slot is allocated by the FIRST such access. A
                    // `temp $!x = 2` whose method never touched `$!x` before it
                    // therefore reached here with no slot baked, so the restore
                    // fell back to writing `env` by name — which nothing in the
                    // body reads — and the attribute kept the temporized value
                    // past the scope. Allocating the slot here is the same slot
                    // the assignment below would allocate a moment later.
                    (name.starts_with('!') && name.len() > 1).then(|| self.alloc_local(name))
                });
                self.code.emit(OpCode::LetSave {
                    name_idx,
                    is_temp: *is_temp,
                    slot,
                });
                // A read-only variable refuses the new value (`temp $x = 3`),
                // or the old one that a bare `temp $x` stores back at the end.
                // The save itself refuses a temporary that holds a value.
                if (value.is_some() || *is_temp)
                    && name.starts_with(|c: char| c.is_alphabetic() || c == '_')
                    && !crate::ast::call_result::is_call_result_name(name)
                {
                    self.code.emit(OpCode::CheckReadOnly(name_idx));
                }
                // Compile the assignment if value is provided
                if let Some(val_expr) = value {
                    if name.starts_with('&') {
                        // With the checks that an assignment to one has.
                        self.compile_stmt(&Stmt::Expr(Expr::AssignExpr {
                            name: name.clone(),
                            expr: val_expr.clone(),
                            is_bind: false,
                        }));
                    } else {
                        self.compile_expr(val_expr);
                        self.emit_set_named_var(name);
                    }
                }
            }
            Stmt::TempMethodAssign { .. } => self.compile_temp_method_assign(stmt, false),
            Stmt::SetLine(line, span) => {
                // No instruction: the line is static data. Attach it to every op
                // emitted for the statements that follow (`CompiledCode::op_lines`),
                // and let the VM read it back from `ip` where a line is observable.
                self.last_source_line = Some(*line);
                self.last_stmt_from = (*span != crate::ast::SrcSpan::NONE).then_some(span.from);
                self.code.set_emit_line(*line);
                // `MVM_COVERAGE_LOG`: one hit record per statement line, only in
                // a process that asked for the log.
                if crate::coverage_log::enabled()
                    && let Some(file) = crate::unit_source_file::current()
                {
                    let record = crate::coverage_log::record(file.as_str(), *line);
                    let idx = self.code.add_constant(Value::str(record));
                    self.code.emit(OpCode::CoverageHit(idx));
                }
            }
            Stmt::Trace { id, line, source } => {
                // `use trace`: the whole message is a compile-time constant, as in
                // rakudo (the statement text and number are fixed by the parse),
                // so the run-time cost of a traced statement is one stderr write.
                // The file is the unit's name as it was spelled, e.g. `-e` or the
                // script path given on the command line.
                let file = crate::unit_source_file::current().map_or("<unknown>", |f| f.as_str());
                let text = format!("{id} ({file} line {line})\n{source}\n");
                let idx = self.code.add_constant(Value::str(text));
                self.code.emit(OpCode::Trace(idx));
            }
        }
    }

    /// Compile the last statement of a `let` block so its result sets the topic.
    /// This allows `exec_let_block_op` to check the topic for success/failure.
    pub(super) fn compile_last_stmt_as_topic(&mut self, stmt: &Stmt) {
        self.compile_tail_stmt_value(stmt);
        self.code.emit(OpCode::SetTopic);
    }

    /// Like [`Self::compile_last_stmt_as_topic`], but leaves the statement's value on
    /// the value stack instead of routing it through the topic. Used for the
    /// final statement of a block compiled in expression context (e.g. a `do`
    /// block), whose value the enclosing `DoBlockExpr` pops off the stack.
    pub(super) fn compile_last_stmt_as_value(&mut self, stmt: &Stmt) {
        self.compile_tail_stmt_value(stmt);
    }

    /// Compile a block-final statement so exactly one value — the statement's
    /// Raku value — is left on the stack. Mirrors the tail-statement arms of
    /// `Compiler::compile`: a tail `if`/`with` yields its branch value (a
    /// module-loaded `sub { ...; LEAVE {...}; with ptr {...} else {...} }` — the
    /// NativeHelpers::Blob shape — used to yield `True` here), a declaration or
    /// assignment yields the assigned value, and only genuinely valueless
    /// statements fall back to `True` ("completed" success).
    pub(super) fn compile_tail_stmt_value(&mut self, stmt: &Stmt) {
        // `FOO: 42`: a labelled statement's value is its statement's (#18283).
        let stmt = self.strip_tail_labels(stmt);
        // The statement is the tail of a bind's source: it hands out its
        // container.
        let rw_branch = std::mem::take(&mut self.rw_tail_branch);
        match stmt {
            Stmt::Expr(expr) if rw_branch && self.names_tail_container(expr) => {
                self.compile_tail_container(expr);
            }
            Stmt::Expr(expr) => {
                // Tail expression escapes the frame (implicit result).
                self.with_escape(true, |c| c.with_stmt_root(|c| c.compile_expr(expr)));
                self.keep_returned_slice(expr);
            }
            Stmt::Call { name, args, .. } => {
                self.compile_tail_stmt_call_value(*name, args);
            }
            Stmt::If {
                cond,
                then_branch,
                else_branch,
                binding_var,
                is_statement_modifier,
                ..
            } => {
                self.rw_tail_branch = rw_branch;
                self.compile_if_value(
                    cond,
                    then_branch,
                    else_branch,
                    binding_var,
                    *is_statement_modifier,
                );
            }
            // A `given`/`when`/`default` statement nets exactly one stack
            // value (ADR-0052), which IS the block value here.
            s if Self::stmt_nets_a_stack_value(s) => {
                self.rw_tail_branch = rw_branch;
                self.compile_stmt(stmt);
                self.rw_tail_branch = false;
            }
            Stmt::Block(body) => {
                self.rw_tail_branch = rw_branch;
                if Self::needs_phaser_block_scope(body) {
                    self.compile_phaser_block_literal_inline(body);
                } else {
                    self.compile_block_inline(body);
                }
            }
            // A loop that nobody collects has no value.
            Stmt::For { .. } | Stmt::While { .. } | Stmt::Loop { .. } => {
                self.compile_stmt(stmt);
                self.code.emit(OpCode::LoadNil);
            }
            s if self.compile_type_decl_value(s) => {}
            crate::ast::sequence!(_) => {
                // A parser wrapper (e.g. a tail `my $*x := ...` bind used as
                // the last statement of a phaser-carrying block or a `let`
                // block), not a real lexical scope -- see
                // `compile_synthetic_block_inline`. The callers here
                // (`compile_phaser_block_scope`, the `let`-block path in
                // `Stmt::Block`'s own compile arm) do not push their own
                // dynamic-var scope, so this statement shares the enclosing
                // block's scope and must stay transparent to it.
                self.compile_sequence_value(stmt);
            }
            // A sigilless term or a constant is read back by its term name.
            Stmt::VarDecl { name, marks, .. } if marks.term != TermMark::No => {
                self.compile_stmt(stmt);
                self.compile_expr(&Expr::BareWord(name.clone()));
            }
            Stmt::VarDecl { name, .. } => {
                let var_name = name.clone();
                self.compile_stmt(stmt);
                if rw_branch {
                    self.rw_tail_branch = true;
                    self.emit_tail_var_stmt_value(stmt, name, false);
                    return;
                }
                let slot = self.alloc_local(&var_name);
                self.code.emit(OpCode::GetLocal(slot));
            }
            Stmt::SubDecl { name, .. }
            | Stmt::ProtoDecl {
                name,
                is_method: false,
                ..
            } => {
                self.compile_stmt(stmt);
                self.compile_expr(&Expr::CodeVar(name.resolve()));
            }
            // `sub f { let $x = 42 }` yields 42, exactly like the bare
            // assignment arm below: the save is bookkeeping, the value is the
            // assignment's. The block's value is what decides whether the
            // frame's `let` saves are kept or restored, so a tail `let` that
            // yielded the fallback `True`/`Nil` made that decision on a value
            // the source never produced (#7646).
            Stmt::Let { .. } | Stmt::TempMethodAssign { .. } => {
                self.compile_let_stmt_as_value(stmt);
            }
            // A sigil-less target is a term (ADR-12441): its value is read
            // back from the term key, not the scalar spelled `name`.
            Stmt::Assign {
                name,
                target_is_sigilless: true,
                ..
            } => {
                self.compile_stmt(stmt);
                self.rw_tail_branch = rw_branch;
                self.emit_tail_var_stmt_value(stmt, name, true);
            }
            Stmt::Assign { name, op, .. }
                if rw_branch && !self.rw_tail_elems_only && matches!(op, AssignOp::Assign) =>
            {
                self.compile_stmt(stmt);
                self.rw_tail_branch = true;
                self.emit_tail_var_stmt_value(stmt, name, true);
            }
            Stmt::Assign { name, .. } => {
                self.compile_stmt(stmt);
                if let Some(&slot) = self.local_map.get(name) {
                    self.code.emit(OpCode::GetLocal(slot));
                } else {
                    self.emit_assigned_by_name(name);
                }
            }
            // A `die` is only completed by a `.resume`, which gives it `Nil`.
            Stmt::Die(_) => {
                self.compile_stmt(stmt);
                self.code.emit(OpCode::LoadNil);
            }
            // `take` answers what it takes.
            Stmt::Take(expr, kind) if *kind != crate::ast::TakeKind::LoopValue => {
                self.compile_take(expr, *kind, true);
            }
            _ => {
                // For genuinely valueless statements (loops, say, etc.),
                // compile normally. Any completed statement counts as success.
                self.unsunk_tail = true;
                self.compile_stmt(stmt);
                self.compile_expr(&Expr::Literal(crate::ast::Literal::TRUE));
            }
        }
    }

    /// Compile PRE phasers in forward source order.
    /// Add the source text of a PRE/POST phaser's condition as a constant and
    /// return its index, for the X::Phaser::PrePost `condition`/message.
    ///
    /// The text is the verbatim source slice the parser captured
    /// (`Stmt::Phaser::condition`) — raku quotes the phaser's argument exactly
    /// as written, braces and line breaks included, which no deparse of the
    /// AST can reproduce. `None` only for a synthesized phaser node that never
    /// came from source.
    fn phaser_condition_idx(&mut self, condition: Option<&Symbol>) -> Option<u32> {
        let src = condition?.resolve();
        Some(self.code.add_constant(Value::str(src)))
    }

    /// Each PRE body is compiled, followed by a CheckPhaser { is_pre: true }.
    pub(super) fn compile_pre_phasers(compiler: &mut Compiler, stmts: &[Stmt]) {
        for s in stmts {
            if let Stmt::Phaser {
                kind: PhaserKind::Pre,
                body,
                condition,
                bare,
                ..
            } = s
            {
                // ADR-0048 Phase 2: `PRE {}` does not take a signature in
                // raku. This helper is the only place a PRE body is compiled
                // (extracted from the enclosing block's statement list by
                // `compile_phaser_block_scope` before `compile_stmt` ever
                // sees the wrapping `Stmt::Phaser`), so the check lives here.
                if !bare && compiler.emit_block_placeholder_die(body) {
                    continue;
                }
                compiler.compile_phaser_body_value(body, *bare);
                let condition_idx = compiler.phaser_condition_idx(condition.as_ref());
                compiler.code.emit(OpCode::CheckPhaser {
                    is_pre: true,
                    condition_idx,
                });
            }
        }
    }

    /// Compile POST phasers in reverse source order.
    /// Each POST body is compiled, followed by a CheckPhaser { is_pre: false }.
    pub(super) fn compile_post_phasers(compiler: &mut Compiler, stmts: &[Stmt]) {
        for s in stmts.iter().rev() {
            if let Stmt::Phaser {
                kind: PhaserKind::Post,
                body,
                condition,
                bare,
                ..
            } = s
            {
                // ADR-0048 Phase 2: `POST {}` does not take a signature in
                // raku — same reasoning as `compile_pre_phasers` above.
                if !bare && compiler.emit_block_placeholder_die(body) {
                    continue;
                }
                compiler.compile_phaser_body_value(body, *bare);
                let condition_idx = compiler.phaser_condition_idx(condition.as_ref());
                compiler.code.emit(OpCode::CheckPhaser {
                    is_pre: false,
                    condition_idx,
                });
            }
        }
    }
}
