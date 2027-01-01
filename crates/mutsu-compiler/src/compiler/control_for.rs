//! One `for`-loop lowering, shared by both source positions.
//!
//! A `for` loop can appear as a statement (`for @xs { ... }`) or as an
//! expression that produces the list of its iteration values (`my @r = do for
//! @xs { ... }`, a routine's tail `for`, `(... for @xs)`). Those two positions
//! used to be compiled by two independent code paths — the `Stmt::For` arm of
//! [`Compiler::compile_stmt`] and `compile_do_for_expr` in `helpers_do_expr.rs`
//! — which each built their own [`crate::opcode::ForLoopSpec`] literal. With 30
//! fields to populate by hand, every new loop feature had to be applied twice
//! and the two copies drifted (the expression copy never emitted loop phasers,
//! never reversed a `.reverse` source's container tag, never autothreaded a
//! typed parameter, and never recorded the loop parameter as this code's own
//! declaration).
//!
//! This module is the single lowering. The only thing the two positions differ
//! in is [`ForParts::collect`]: whether each iteration's value is gathered and
//! left on the stack.

use super::*;

/// Everything a `for` construct's lowering needs, independent of the position
/// it was written in.
pub(super) struct ForParts<'a> {
    pub iterable: &'a Expr,
    pub param: &'a Option<String>,
    pub param_def: &'a Option<crate::ast::ParamDef>,
    pub params: &'a [String],
    pub params_def: &'a [crate::ast::ParamDef],
    pub body: &'a [Stmt],
    pub label: &'a Option<String>,
    pub mode: crate::ast::ForMode,
    pub rw_block: bool,
    pub explicit_zero_params: bool,
    pub is_statement_modifier: bool,
    pub uses_block_magic: bool,
    /// Expression position: collect every iteration's value and leave the
    /// resulting list on the stack. Statement position leaves nothing.
    pub collect: bool,
}

impl Compiler {
    /// Whether the loop source is one subscript that may name a single element
    /// (`for @a[0]`, `for %h{$k}`, `for $o.x[0]`): not a slice by its syntax,
    /// nor a type name's parameterization.
    // Cost: O(1).
    pub(super) fn is_element_loop_source(&self, iterable: &Expr) -> bool {
        match iterable {
            Expr::Index {
                target,
                index,
                is_positional,
                ..
            } => {
                !Self::for_index_is_slice(index)
                    && !self.subscript_may_parameterize(target, *is_positional)
            }
            // `for @a[0; 1]`, `for %h{'a'; 'b'}` (#23213).
            Expr::MultiDimIndex { dimensions, .. } => {
                !dimensions.iter().any(Self::multidim_dim_is_slice_syntax)
            }
            _ => false,
        }
    }

    /// Whether the subscript of `target` may parameterize a type and be read
    /// without `OpCode::TypeNameSubscript`, which tells a type from the value
    /// of a routine (`f[0]`) at run time: only `[ ]` compiles to one.
    // Cost: O(1) expected.
    fn subscript_may_parameterize(&self, target: &Expr, is_positional: bool) -> bool {
        matches!(target, Expr::BareWord(name)
            if name != "self"
                && !is_positional
                && !self.local_map.contains_key(name)
                && !self.names_sigilless_binding(name))
    }

    /// Whether the loop source is what a hyper operator or a hyper coercion
    /// (`>>.Int`) answers: values, but for the Array it makes of an Array. A
    /// method of another name may be an accessor, whose container each item is.
    // Cost: O(d), d = parentheses around `iterable`.
    fn is_hyper_source(iterable: &Expr) -> bool {
        match iterable.peel_parens() {
            Expr::HyperMethodCall { name, quoted, .. } => {
                !quoted
                    && matches!(
                        name.as_str(),
                        "Int"
                            | "UInt"
                            | "Num"
                            | "Rat"
                            | "Real"
                            | "Numeric"
                            | "Complex"
                            | "Str"
                            | "Stringy"
                            | "Bool"
                            | "abs"
                            | "succ"
                            | "pred"
                            | "chars"
                            | "uc"
                            | "lc"
                    )
            }
            Expr::HyperOp { .. } => true,
            _ => false,
        }
    }

    /// The target, index and kind of a slice the loop source `iterable` takes
    /// of a value (`$x[0, 1]`, `(@a[1..2])`, `$h{*}`), whose elements the loop
    /// may write. Not a type name's parameterization, nor `%h<a b>`, which has
    /// its own lane.
    // Cost: O(d), d = parentheses around `iterable`.
    fn loop_slice_through_expression<'e>(
        &self,
        iterable: &'e Expr,
    ) -> Option<(&'e Expr, &'e Expr, bool)> {
        let Expr::Index {
            target,
            index,
            is_positional,
            ..
        } = iterable.peel_parens()
        else {
            return None;
        };
        let names_type = self.subscript_may_parameterize(target, *is_positional);
        let is_slice = if *is_positional {
            Self::for_index_is_slice(index)
        } else {
            matches!(index.as_ref(), Expr::Whatever)
        };
        (is_slice && !names_type).then_some((target, index, *is_positional))
    }

    /// Compile the subscript `element` for the container it names: the
    /// element's own, the deferred token of a missing element, or the bare
    /// value of an immutable List.
    // Cost: O(n), n = nodes of `element`.
    pub(super) fn compile_element_reference(&mut self, element: &Expr) {
        let saved_autovivify = std::mem::replace(&mut self.scalar_bind_autovivify, true);
        let saved_terminal = std::mem::replace(&mut self.bind_terminal, true);
        let saved_raw_list_elem = std::mem::replace(&mut self.raw_list_elem_terminal, true);
        self.compile_expr(element);
        if Self::is_outer_entry(element) {
            self.emit_outer_entry_cell();
        }
        self.scalar_bind_autovivify = saved_autovivify;
        self.bind_terminal = saved_terminal;
        self.raw_list_elem_terminal = saved_raw_list_elem;
    }

    /// The scalar variable whose elements `iterable` lists: `$b` of `$b.list`,
    /// `$b.values`, `@$b` and `$b[]`.
    // Cost: O(1), nested parentheses aside.
    fn elements_of_scalar(iterable: &Expr) -> Option<&Expr> {
        let source = match iterable.peel_parens() {
            Expr::MethodCall {
                target,
                name,
                args,
                modifier: None,
                quoted: false,
                ..
            } if args.is_empty() && matches!(name.as_str(), "list" | "values" | "List") => target,
            Expr::Contextualizer {
                kind: crate::ast::ContextKind::List,
                inner,
            } => inner,
            Expr::ZenSlice(inner) => inner,
            _ => return None,
        };
        let source = source.peel_parens();
        matches!(source, Expr::Var(_)).then_some(source)
    }

    /// Compile an [`Self::is_element_loop_source`] source: read the element as
    /// a list literal holding it does (`(@a[0],)`), as its container or as the
    /// deferred token of a missing element, then let
    /// `OpCode::ForElementSource` make the loop's list of what was read.
    // Cost: O(n), n = nodes of `iterable`.
    pub(super) fn compile_element_loop_source(&mut self, iterable: &Expr) {
        self.compile_element_reference(iterable);
        let name = self
            .interpolation_part_name(iterable)
            .map(|name| self.code.add_constant(Value::str(name.resolve())));
        self.code.emit(OpCode::ForElementSource(name));
    }

    /// The storage key of the sigilless binding a loop iterates (`for x`).
    // Cost: O(p + l), p = parentheses around `iterable`, l = its name's length.
    fn sigilless_loop_source_name(&self, iterable: &Expr) -> Option<String> {
        match iterable.peel_parens() {
            Expr::BareWord(name) if self.names_sigilless_binding(name) => {
                Some(crate::term_names::term_key(name))
            }
            _ => None,
        }
    }

    /// Whether a multi-dimensional subscript's dimension is written as a slice
    /// (`*`, an index list, a range).
    // Cost: O(1).
    pub(super) fn multidim_dim_is_slice_syntax(dim: &Expr) -> bool {
        matches!(dim, Expr::Whatever | Expr::ArrayLiteral(_)) || Self::for_index_is_slice(dim)
    }

    /// The declaration and the name of the scalar that a loop's source declares
    /// (`for (my $q = 7) {...}`, `for my $ = 7 {...}`): the loop's one item is
    /// that variable's container.
    // Cost: O(p), p = the parentheses around the source.
    fn for_declared_scalar_source(iterable: &Expr) -> Option<(&Stmt, &String)> {
        let Expr::DoStmt(stmt) = iterable.peel_parens() else {
            return None;
        };
        match stmt.as_ref() {
            Stmt::VarDecl {
                name,
                is_state: false,
                is_our: false,
                constant: None,
                bind: None,
                ..
            } if !name.starts_with(['@', '%', '&']) => Some((stmt.as_ref(), name)),
            _ => None,
        }
    }

    /// Compile a `for` construct in either position.
    ///
    /// Statement callers must have run the statement-level source desugars
    /// (`for @a[*]`, element-source writeback) first; those rewrite the whole
    /// `Stmt::For` and re-enter `compile_stmt`, so they are not part of this
    /// lowering.
    pub(super) fn compile_for_construct(&mut self, parts: ForParts<'_>) {
        // `{ say @_ } for 1, 2` loops with the block that is written.
        let parts = match parts.body {
            [Stmt::Block(block)]
                if parts.is_statement_modifier
                    && self.branch_takes_own_args(parts.iterable, block) =>
            {
                ForParts {
                    body: block,
                    is_statement_modifier: false,
                    ..parts
                }
            }
            _ => parts,
        };
        // `for 1, 2 { say @_ }`: the block takes `*@_`.
        if parts.param.is_none()
            && parts.params.is_empty()
            && !parts.explicit_zero_params
            && !parts.is_statement_modifier
            && self.branch_takes_own_args(parts.iterable, parts.body)
        {
            let params = ["@_".to_string()];
            let params_def = [crate::ast::legacy_slurpy_param("@_")];
            self.with_own_args(|c| {
                c.compile_for_parts(ForParts {
                    params: &params,
                    params_def: &params_def,
                    ..parts
                })
            });
        } else {
            self.compile_for_parts(parts);
        }
    }

    /// [`Self::compile_for_construct`] with the block's parameters known.
    // Cost: that of the body, twice where `for_own_map` applies.
    fn compile_for_parts(&mut self, parts: ForParts<'_>) {
        if self.loop_may_call_own_map(&parts) {
            self.compile_for_or_own_map(parts, Self::compile_for_loop);
        } else {
            self.compile_for_loop(parts);
        }
    }

    /// [`Self::compile_for_parts`] as a loop of this frame.
    // Cost: that of the body.
    pub(super) fn compile_for_loop(&mut self, parts: ForParts<'_>) {
        let rewritten;
        let parts = if parts.is_statement_modifier
            && let Some(body) = self.hoist_feed_body(parts.body)
        {
            rewritten = body;
            ForParts {
                body: &rewritten,
                ..parts
            }
        } else {
            parts
        };
        // `for @CALLER::d` aliases the caller's elements (#23397).
        let caller_elements =
            super::pseudo_stash_store::caller_variable_as_subscript(parts.iterable);
        let parts = match &caller_elements {
            Some(iterable) => ForParts { iterable, ..parts },
            None => parts,
        };
        // `for (my $q = 7) {...}` loops over the declared variable itself.
        let declared;
        let parts = if let Some((decl, name)) = Self::for_declared_scalar_source(parts.iterable) {
            self.compile_stmt(decl);
            declared = Expr::Var(name.clone());
            ForParts {
                iterable: &declared,
                ..parts
            }
        } else {
            parts
        };
        let ForParts {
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
            collect,
        } = parts;

        // The list of a collecting loop holds the topic itself when the last
        // statement may choose it (`do for @a { $_ // 0 }`).
        let topic_collected = collect
            && self.copied_loop_body != body.as_ptr() as usize
            && matches!(body.last(), Some(Stmt::Expr(tail)) if Self::chooses_topic(tail));
        let topic_unobservable = |body: &[Stmt]| {
            !topic_collected && super::for_topic_alias::topic_alias_unobservable(body)
        };
        // `for ($a) { $_++ }` writes `$a` as `for $a { $_++ }` does.
        let topic_loop = param.is_none() && params.is_empty() && !explicit_zero_params;
        let iterable = match (iterable, iterable.peel_parens()) {
            (Expr::Grouped(_), inner @ Expr::Var(name))
                if topic_loop && self.scalar_var_is_item_container(name) =>
            {
                inner
            }
            _ => iterable,
        };

        // A loop parameter spelled `$self` is the user lexical (ADR-0061).
        let self_lexical = |p: &String| {
            if p == "self" {
                crate::env::LEX_SELF.to_string()
            } else {
                p.clone()
            }
        };
        let lex_param = param.as_ref().map(self_lexical);
        let lex_params: Vec<String> = params.iter().map(self_lexical).collect();
        let (param, params) = (&lex_param, lex_params.as_slice());

        // `&?BLOCK` / `.leave` in the body need the loop's own block as a
        // callable value. Build it up-front and stash it in a fresh local;
        // `ForLoopSpec::block_callable_local` hands it to the VM.
        let block_callable_local = if uses_block_magic {
            // A loop in sink context sinks its body's last statement, also
            // when the body runs again through `&?BLOCK` (`.map(&?BLOCK)`
            // walks a tree; rakudo sinks the tail statically, #20450): a
            // trailing `Nil` makes the tail an ordinary, sunk statement.
            let closure_body: Vec<Stmt> = if collect {
                body.to_vec()
            } else {
                let mut stmts = body.to_vec();
                stmts.push(Stmt::Expr(Expr::Literal(crate::ast::Literal::NIL)));
                stmts
            };
            let body = closure_body.as_slice();
            let closure = if param.is_none() && params.is_empty() && !explicit_zero_params {
                Expr::AnonSub {
                    body: body.to_vec(),
                    is_rw: rw_block,
                    is_raw: false,
                    is_block: true,
                    doc: Default::default(),
                }
            } else {
                let (closure_params, closure_param_defs) = if params.is_empty() {
                    (
                        param.iter().cloned().collect(),
                        param_def.iter().cloned().collect(),
                    )
                } else {
                    (params.to_vec(), params_def.to_vec())
                };
                Expr::AnonSubParams {
                    params: closure_params,
                    param_defs: closure_param_defs,
                    return_type: None,
                    body: body.to_vec(),
                    is_rw: rw_block,
                    is_raw: false,
                    custom_traits: Default::default(),
                    is_whatever_code: false,
                    declarator: crate::ast::RoutineDeclarator::Block,
                }
            };
            self.compile_expr(&closure);
            let local =
                self.alloc_fresh_local(&format!("__mutsu_for_block_callable_{}", self.tmp_counter));
            self.tmp_counter += 1;
            self.code.emit(OpCode::SetLocal(local));
            Some(local)
        } else {
            None
        };

        // A block with a written parameter has no `$_` of its own, unless a
        // parameter is `$_` itself (`ForLoopSpec::owns_topic`).
        let owns_topic = match param {
            Some(name) => name == "_",
            None => params.is_empty() || params.iter().any(|name| name == "_"),
        };
        // A `LAST` reads the one placeholder of its block (`$^a`) as it reads
        // the parameters of a list.
        let last_params = match param {
            Some(name) if params.is_empty() && name.contains('^') => std::slice::from_ref(name),
            _ => params,
        };
        // `collect` is exactly "this caller wants the body's trailing value", which is
        // what decides whether the phaser lowering must preserve it across appended
        // NEXT/LEAVE bodies.
        let (pre_stmts, mut loop_body, post_stmts) = self.expand_loop_phasers(
            body,
            label.as_deref(),
            collect,
            last_params,
            super::helpers_phasers::PhasedLoop::For { owns_topic },
        );
        // `do for @a { (my $q = 3) }` collects `$q` as `my $q = 3` does.
        if collect && let Some(declared) = Self::parenthesized_declaration(loop_body.last()) {
            loop_body.pop();
            loop_body.push(declared);
        }
        for s in &pre_stmts {
            self.compile_stmt_of_sunk_block(s);
        }

        // A sigilless loop parameter is a term, stored under its term key
        // (ADR-12441): `-> \t` binds `\t`, never the key a same-named `$t`
        // uses. The parser already spells a multi-parameter `\k`, which IS
        // that key; a single parameter is spelled bare and keyed here.
        let storage_param = param.as_ref().map(|p| match param_def {
            Some(def) if def.sigilless && !p.starts_with('\\') => crate::term_names::term_key(p),
            _ => p.clone(),
        });
        let param = &storage_param;
        // A single named param (`-> $k`) is bound by the VM directly, by name,
        // without overriding `$_`.
        let param_idx = param
            .as_ref()
            .map(|p| self.code.add_constant(Value::str(p.clone())));
        // A multi-parameter loop whose plain `$` parameters the body reaches
        // only through their slots: the VM binds each batch into fresh slots
        // under the parameters' names, and there is no bind prefix
        // (`ForLoopSpec::multi_param_slot_base`).
        let multi_slot_params = param.is_none()
            && !rw_block
            && block_callable_local.is_none()
            && !matches!(mode, crate::ast::ForMode::Race | crate::ast::ForMode::Hyper)
            && !params
                .iter()
                .any(|p| self.local_map.contains_key(p.as_str()))
            && !Self::stmts_declare_routines(&loop_body)
            && !super::body_scans::loop_param_slot_hazard(&loop_body)
            && super::for_multi_slot::multi_params_bind_in_slots(params, params_def, &loop_body);
        let bind_stmts = if multi_slot_params {
            Vec::new()
        } else {
            let bare_items = params_def.iter().any(|def| def.slurpy)
                && self.receiver_provably_yields_bare_items(iterable);
            let mut slurpies = Vec::new();
            if bare_items {
                slurpies.extend_from_slice(params_def);
                crate::ast::slurpy_elems::mark_exposed_slurpies(&mut slurpies, &loop_body);
            }
            Self::build_for_bind_stmts(
                param,
                param_def,
                param_idx,
                params,
                if bare_items { &slurpies } else { params_def },
                rw_block,
                bare_items,
            )
        };

        // A sigilless raw binding (`-> \v`) aliases the source element directly;
        // in Raku it is writable and modifications propagate back to the source
        // container (`for @a -> \v { v = 99 }` mutates @a, and `for %h.kv -> \k,
        // \v { v = 9 }` / `for %h.values -> \v` write back through the value
        // alias). Treat it like an rw param: don't mark it readonly, and write
        // modifications back. `-> $v is raw` is the same binding.
        let has_raw_alias = param_def
            .iter()
            .chain(params_def)
            .any(crate::ast::ParamDef::aliases_element);
        // rw params come from `<->` or an `is rw` trait — for multi-param blocks
        // the per-param defs live in `params_def`, not `param_def`.
        let has_rw = rw_block
            || has_raw_alias
            || param_def
                .as_ref()
                .is_some_and(|def| def.traits.iter().any(|t| t == "rw"))
            || params_def
                .iter()
                .any(|def| def.traits.iter().any(|t| t == "rw"));
        // `is copy` also makes the param writable (but without writeback); so
        // does `is raw`, which aliases whatever container the element is (a
        // Proxy element runs its STORE; a plain value stays refused when the
        // alias is assigned).
        let has_copy = param_def
            .as_ref()
            .is_some_and(|def| def.traits.iter().any(|t| t == "copy"))
            || params_def
                .iter()
                .any(|def| def.traits.iter().any(|t| t == "copy"))
                // Another parameter of the same turn that writes through still
                // needs the items' containers; `multi_param_is_copy` tells the
                // parameters apart.
                && !params_def.iter().any(|def| {
                    let has = |name: &str| def.traits.iter().any(|t| t == name);
                    has("rw") || def.aliases_element() || rw_block && !has("copy")
                });
        // `is raw` aliases the element's own container: writable like `is rw`
        // (a Proxy element runs its STORE), but a value element is not refused.
        let has_raw = param_def
            .as_ref()
            .is_some_and(|def| def.traits.iter().any(|t| t == "raw"))
            || params_def
                .iter()
                .any(|def| def.traits.iter().any(|t| t == "raw"));

        // Statements that bind the loop parameters (`-> \a, @b, %c`) and mark
        // them read-only. They must run — and the params must be bound —
        // *before* any hoisted body `sub` closes over them, so a sub declared in
        // the body (e.g. a `GENERATE-USAGE` that references the loop's
        // `@expected`) captures this iteration's value, not the previous one.
        // Kept separate from `loop_body` so the hoist is emitted after them.
        let mut bind_prefix: Vec<Stmt> = Vec::new();
        if !bind_stmts.is_empty() {
            bind_prefix = bind_stmts;
            // The loop signature DECLARES these names; the binds are plain
            // assignments, so record them for `use strict` (see
            // `CompiledCode::param_bind_names`).
            for p in params {
                if !self.code.param_bind_names.contains(p) {
                    self.code.param_bind_names.push(p.clone());
                }
            }
            // After binding multi-param variables, mark them readonly (unless
            // the block uses `<->` or `is rw`). Skip @-sigil and %-sigil params:
            // they bind to a mutable Array/Hash container, so assignments must
            // be allowed. Also skip params whose OWN def is writable (`is copy`
            // / `is rw` / sigilless) — `-> $x is copy, $fn` must leave $x
            // assignable while $fn stays readonly.
            // `<->` makes every parameter writable. Per-parameter `is rw`,
            // `is copy`, and sigilless bindings only make their own slot
            // writable; a plain sibling must remain readonly.
            if !rw_block {
                for def in param_def.iter().chain(params_def) {
                    if let Some(sub_params) = &def.sub_signature {
                        crate::param_destructure::mark_readonly_targets(
                            sub_params,
                            &mut bind_prefix,
                        );
                    }
                }
            }
            if !rw_block && !params.is_empty() {
                for (i, p) in params.iter().enumerate() {
                    let per_param_writable = params_def.get(i).is_some_and(|d| {
                        d.sigilless
                            || d.traits
                                .iter()
                                .any(|t| t == "rw" || t == "raw" || t == "copy")
                    }) || (params_def.get(i).is_none()
                        && p.starts_with('\\'));
                    if !p.starts_with('@') && !p.starts_with('%') && !per_param_writable {
                        bind_prefix.push(Stmt::MarkReadonly(
                            p.clone(),
                            crate::ast::ReadonlyKind::Alias,
                        ));
                    }
                }
            }
        }

        let readonly_marked_names = bind_prefix
            .iter()
            .filter_map(|stmt| match stmt {
                Stmt::MarkReadonly(name, _) => Some(name.clone()),
                _ => None,
            })
            .collect();
        let arity = Self::for_chunk_arity(params, params_def);
        // `for (@a[0][1])` is `for @a[0][1]`.
        let iterable = match iterable.peel_parens() {
            element if self.is_element_loop_source(element) => element,
            _ => iterable,
        };
        let normalized_iterable = self.normalize_for_iterable(iterable);
        // A `for`-loop handles `is rw` write-back through its own
        // `TagContainerRef` mechanism, so the iterable's synthetic
        // single-element wrap (`for $a` -> `ArrayLiteral([$a])`) must NOT also
        // box `$a` into an aliasing `ContainerRef` cell -- doing so would write
        // that shared cell back into `$a` and create a self-referential cycle
        // (infinite loop on the next read). Explicit lists still need their
        // normal scalar-container aliasing: `for $a, 1 -> \x, $value` binds
        // `\x` to `$a`'s container, so a typed `$a` rejects an out-of-range
        // assignment just as it does outside the loop.
        let synthetic_scalar_wrap = matches!(
            iterable,
            Expr::Var(name) if self.scalar_var_is_item_container(name)
        ) || matches!(
            iterable,
            Expr::Grouped(inner)
                if matches!(inner.as_ref(), Expr::Var(name) if self.scalar_var_is_item_container(name))
        );
        // `for $.w { $_ = 5 }`: `$.w` is `$(self.w)`, whose container is not a
        // variable of this frame.
        let written_accessor = match iterable.peel_parens() {
            Expr::Var(name)
                if synthetic_scalar_wrap
                    && Self::is_dot_twigil_scalar(name)
                    && (has_raw
                        || has_rw && !has_copy
                        || param.is_none() && params.is_empty() && !topic_unobservable(body)) =>
            {
                name.strip_prefix('.')
            }
            _ => None,
        };
        let saved_suppress = self.suppress_list_var_alias;
        self.suppress_list_var_alias = saved_suppress || synthetic_scalar_wrap;
        // An associative multidimensional slice used as a loop source must
        // hand the loop its leaf containers.  Cookie::Jar clears selected
        // entries through a hash held by `for %store{*;*} -> $store`; a plain
        // read would copy each nested Hash and make its `:delete` invisible
        // to the source.  Keep positional slices on their existing path: that
        // family has separate pending writeback semantics.
        //
        // A positional slice (`for @a[1;*] <-> $x { ... }`) does the same for
        // an rw loop: the op promotes each selected leaf to a cell, so the loop
        // variable aliases the leaf (#19339).
        if let Expr::MultiDimIndex {
            target,
            dimensions,
            is_positional,
        } = &normalized_iterable
            && (((param.is_none() && params.is_empty()) || has_rw && !has_copy)
                && dimensions.iter().any(Self::multidim_dim_is_slice_syntax)
                || !is_positional
                    && dimensions
                        .iter()
                        .all(|dimension| matches!(dimension, Expr::Whatever)))
        {
            self.compile_expr(target);
            for dimension in dimensions {
                self.compile_expr(dimension);
            }
            self.code.emit(OpCode::MultiDimIndexBindRef {
                ndims: dimensions.len() as u32,
                is_positional: *is_positional,
            });
        } else if let Expr::Index {
            target,
            index,
            is_positional: true,
            ..
        } = &normalized_iterable
            && matches!(target.as_ref(), Expr::ArrayVar(_))
            && Self::for_index_is_slice(index)
            && ((param.is_none() && params.is_empty()) || has_rw && !has_copy)
        {
            // `for @a[1..*-1] <-> $t { $t = ... }` / `for @a[1, 2] { $_ *= 2 }`:
            // the loop variable aliases each selected element, so the slice
            // hands the loop the elements' containers, exactly as
            // `my @s := @a[1, 2]` does.
            self.compile_expr(target);
            self.compile_expr(index);
            self.code.emit(OpCode::IndexAutovivifyLazyTerminal {
                is_positional: true,
                raw_list_elem: false,
            });
            self.emit_slice_fatalize(None);
        } else if let Some((target, index, is_positional)) =
            self.loop_slice_through_expression(&normalized_iterable)
            && (param.is_none() && params.is_empty() && !topic_unobservable(body)
                || has_rw && !has_copy)
        {
            // `for $x[0, 1] { $_ = 9 }`, `for ($o.list[1..2]) <-> $t { }`: the
            // same for a slice of anything else that holds elements (#23213).
            let cells = self.core_list_cells(target, super::list_item_cells::containers_source);
            match &cells {
                Some(cells) => self.compile_expr(cells),
                None => self.compile_slice_loop_root(target),
            }
            self.compile_expr(index);
            self.code.emit(OpCode::IndexAutovivifyLazyTerminal {
                is_positional,
                raw_list_elem: true,
            });
            self.emit_slice_fatalize(None);
        } else if (param.is_none() && params.is_empty() || (has_rw || has_raw) && !has_copy)
            && let Some(source) = self
                .symbolic_container_source(iterable)
                .or_else(|| self.assigned_element_source(iterable))
        {
            match &source {
                // `for ($o.a = 4, 5) { $_++ }`: an `@` attribute has no Scalar,
                // so the loop takes its elements.
                Expr::Var(name) if crate::ast::call_result::is_call_result_name(name) => {
                    self.compile_expr(&source);
                    self.emit_wrap_var_ref(name);
                    self.code.emit(OpCode::ForElementSource(None));
                }
                // `for $::($n) { $_ = 5 }`: the variable the name spells.
                _ => self.compile_choice_operand(&source, true),
            }
        } else if self.is_element_loop_source(&normalized_iterable)
            || (param.is_none() && params.is_empty() || has_rw && !has_copy)
                && matches!(&normalized_iterable, Expr::Index { index, is_positional: false, .. }
                    if !matches!(index.as_ref(), Expr::Whatever))
        {
            // `for @a[0] { $_++ }` binds the element's own container.
            self.compile_element_loop_source(&normalized_iterable);
        } else if let Some(attr) = written_accessor {
            self.compile_expr(iterable.peel_parens());
            let idx = self.code.add_constant(Value::str(attr.to_string()));
            self.code.emit(OpCode::ForAccessorItem(idx));
        } else if (has_raw
            || has_rw && !has_copy
            || param.is_none() && params.is_empty() && !topic_unobservable(body))
            && let Some(name) = self.sigilless_loop_source_name(iterable)
        {
            // `my \x = $s; for x { $_ = 5 }`: the container `x` is bound to
            // (#24488).
            self.compile_expr(iterable.peel_parens());
            self.emit_wrap_var_ref(&name);
            self.code.emit(OpCode::ForElementSource(None));
        } else if (has_raw
            || has_rw && !has_copy
            || param.is_none() && params.is_empty() && !topic_unobservable(body))
            && (Self::itemized_operand(iterable.peel_parens()).is_some()
                || Self::container_behind_item(iterable).is_some())
        {
            // `for $(5) -> \x { x = 6 }`; `for $y.item { $_ = 3 }` is `for $($y)`.
            let as_item = Self::itemized_operand(iterable.peel_parens())
                .is_none()
                .then(|| Self::container_behind_item(iterable))
                .flatten()
                .map(|inner| Expr::Contextualizer {
                    kind: crate::ast::ContextKind::Item,
                    inner: Box::new(inner.clone()),
                });
            let item = as_item.as_ref().unwrap_or(iterable.peel_parens());
            if let Some(source) =
                Self::itemized_container_source(item).filter(|s| self.is_element_loop_source(s))
            {
                self.compile_element_reference(source);
                self.code.emit(OpCode::ItemizeContainer);
            } else {
                self.compile_expr(item);
                self.emit_item_container();
            }
            self.code.emit(OpCode::ForElementSource(None));
        } else if (param.is_none() && params.is_empty() || (has_rw || has_raw) && !has_copy)
            && Self::is_choice_topic(iterable)
        {
            // `for $c // 2 { $_ = 5 }`: the loop's single item is the operand
            // the choice picked, aliased when it is a variable (#20102).
            self.compile_choice_topic_items(iterable);
        } else {
            // `for |@a { $_++ }` writes `@a` (#23155), unless the loop only
            // reads its items.
            let writes_items = has_raw
                || has_rw && !has_copy
                || param.is_none() && params.is_empty() && !topic_unobservable(body);
            self.slip_elements_copied =
                !writes_items && matches!(normalized_iterable.peel_parens(), Expr::ArrayLiteral(_));
            let writes_cut_list = !writes_items
                && (super::list_item_cells::cuts_lists(&normalized_iterable)
                    || super::list_item_cells::is_nested_slice(normalized_iterable.peel_parens()))
                && (param.as_deref().is_some_and(|p| {
                    super::list_item_cells::writes_element_of(body, p.trim_start_matches('@'))
                }) || param_def
                    .as_ref()
                    .is_some_and(super::list_item_cells::has_writable_part));
            let cells = (writes_items || writes_cut_list)
                .then(|| {
                    self.core_list_cells(
                        &normalized_iterable,
                        super::list_item_cells::containers_source,
                    )
                })
                .flatten()
                .or_else(|| {
                    (writes_items && (has_rw || super::body_scans::writes_topic(body)))
                        .then(|| {
                            self.core_list_cells(
                                &normalized_iterable,
                                super::list_item_cells::sorted_copies,
                            )
                        })
                        .flatten()
                })
                .or_else(|| {
                    self.unit_writes
                        .pair_values
                        .then(|| super::list_item_cells::slipped_pairs(&normalized_iterable))
                        .flatten()
                });
            // `for do { $x } { $_++ }`: the variable the block answers.
            let through_block = writes_items
                && cells.is_none()
                && Self::is_block_argument(iterable.peel_parens())
                && self.compile_bind_through_block(iterable.peel_parens(), true, false);
            let elements = self.emit_for_nominal_param(iterable, &normalized_iterable);
            if !through_block {
                self.compile_expr(cells.as_ref().unwrap_or(&normalized_iterable));
            }
            if writes_cut_list && cells.is_none() {
                self.keep_slice_containers(normalized_iterable.peel_parens());
            }
            if writes_items {
                if let Some(op @ OpCode::MakeArray(_)) = self.code.ops.last_mut()
                    && let OpCode::MakeArray(n) = *op
                {
                    *op = OpCode::MakeArrayOfRefs(n);
                }
                self.mark_trailing_slip_as_cells(&normalized_iterable);
                if let Some(source) = Self::elements_of_scalar(&normalized_iterable) {
                    self.compile_expr(source);
                    self.code.emit(OpCode::ForBufElements);
                }
                // `my @b := Buf.new(1, 2); $_++ for @b`
                if cells.is_none() && matches!(normalized_iterable.peel_parens(), Expr::ArrayVar(_))
                {
                    self.code
                        .emit(OpCode::HeldCells(crate::opcode::HeldCells::Buf));
                }
            }
            if let Some(elements) = elements {
                self.code.patch_jump(elements);
            }
            // `for $obj.attr <-> $v { $v = ... }` / `for $obj."$name"() { $_ = ... }`
            // alias the attribute's own container, exactly as `my $c :=
            // $obj.attr` does: ask an accessor-shaped source for its container
            // (ADR-0067). A non-accessor method, a non-`rw` accessor or an
            // aggregate attribute ignores the request and yields its value.
            let topic_loop = param.is_none() && params.is_empty();
            if (topic_loop || has_rw && !has_copy) && Self::is_accessor_shaped_source(iterable) {
                self.mark_trailing_method_call_as_accessor_ref();
            }
            // `for %h.values { ... }` whose body cannot observe whether `$_`
            // is the element's container (#14495's analysis) needs no element
            // containers: read the values instead of promoting every element
            // of the source to a shared cell first.
            if topic_loop
                && !has_rw
                && Self::for_iterable_is_values_alias(iterable)
                && topic_unobservable(body)
            {
                self.demote_trailing_values_call_to_read();
            }
            // `for %h.values -> $v { ... }` with a plain readonly `$v` binds
            // each value, not the element's container: rakudo's readonly
            // parameter takes the decontainerized value, so `$c := $v` keeps
            // the value after a later `%h<k> = ...`. The element cells are
            // then never needed, as long as the body cannot store into the
            // source while the loop runs: a value read ahead from the snapshot
            // would miss that store, where rakudo reads each container as it
            // binds it. The allow-list of `param_alias_unobservable` calls no
            // user code, so naming the source is the only way to reach it.
            if !topic_loop
                && !has_rw
                && !has_raw
                && params.is_empty()
                && let Some(p) = param.as_deref()
                && p.chars()
                    .next()
                    .is_some_and(|c| c.is_alphabetic() || c == '_')
                && param_def.as_ref().is_none_or(|d| !d.sigilless)
                && Self::for_iterable_is_values_alias(iterable)
                && let Some(source) = Self::for_iterable_source_name(iterable)
                && source.starts_with('%')
                && super::for_topic_alias::param_alias_unobservable(body, p)
                && !super::for_topic_alias::body_names_hash(body, &source[1..])
            {
                self.demote_trailing_values_call_to_read();
            }
        }
        self.suppress_list_var_alias = saved_suppress;
        // `$p` that holds an Array without a Scalar (`Positional $p`,
        // `my $p := @a`) hands out the elements of the Array, as `@$p` does.
        let bare_scalar = !synthetic_scalar_wrap
            && matches!(iterable.peel_parens(), Expr::Var(name)
                if name.starts_with(|c: char| c.is_alphabetic()));
        // The topic of `for @a.kv { }`, or the one parameter of
        // `for @a.kv -> \v { }`, is an index or an element, by turns: the items
        // are not the source's, one for one, and an element is its container.
        let source_name = (written_accessor.is_none()
            && (!params.is_empty() || !Self::for_iterable_is_kv(iterable)))
        .then(|| Self::for_iterable_source_name(iterable))
        .flatten();
        if let Some(source_name) = source_name {
            // `for $b` in a block that declares `$^b` iterates the placeholder,
            // which lives under `^b`: tag that name and its slot, as the read
            // of the iterable itself resolved it.
            let source_name = self
                .placeholder_name_for(&source_name)
                .unwrap_or(source_name);
            // The writes reach the elements; none is owed to `$p` itself.
            let source_slot = self
                .local_map
                .get(source_name.as_str())
                .copied()
                .filter(|_| !bare_scalar);
            let source_name = if bare_scalar {
                format!("${source_name}")
            } else {
                source_name
            };
            let source_idx = self.variable_name_constant(&source_name);
            if Self::for_iterable_is_reversed(iterable) {
                self.code
                    .emit(OpCode::TagContainerRefReversed(source_idx, source_slot));
            } else {
                self.code
                    .emit(OpCode::TagContainerRef(source_idx, source_slot));
            }
        }
        // `$l := [1, 2]` after the declaration: only the binding knows whether
        // a container is around the value.
        if synthetic_scalar_wrap
            && let Expr::Var(name) = iterable.peel_parens()
            && !self.rebound_scalars.keeps_binding(name)
        {
            let name_idx = self.variable_name_constant(name);
            let slot = self.local_map.get(name).copied();
            // The tag of `for @$l`: the elements belong to what `$l` holds.
            let tag_idx = self.code.add_constant(Value::str(format!("${name}")));
            self.code.emit(OpCode::ForReboundSource {
                name_idx,
                tag_idx,
                slot,
            });
        }
        // If the for-loop parameter name already has a local slot (a free
        // variable's, say), tell the VM so it can keep the local in sync with
        // the env on each iteration and on redo.
        // A scalar, array, hash or sigilless parameter with no slot yet gets
        // one for the loop (#17530): the VM binds it into `param_local` as well
        // as `env` on every
        // iteration, so a body read is a slot read instead of a by-name scope
        // walk. The slot is retired after the loop (as a multi-parameter loop's
        // fresh names are), so a later read of the name is the enclosing
        // binding again. A body that declares an `our` routine, a proto or a
        // `use` keeps the by-name binding (`loop_param_slot_hazard`).
        let fresh_single_param = param
            .as_ref()
            .filter(|p| {
                !p.is_empty()
                    && p.as_str() != "_"
                    && !p.starts_with(['&', '^', '!', '.', '*', '?'])
                    && !p.contains("::")
                    && !self.local_map.contains_key(p.as_str())
                    && !super::body_scans::loop_param_slot_hazard(&loop_body)
            })
            .cloned();
        // A plain `-> $w` parameter whose body cannot observe how it is bound
        // (the topic's allow-list, and no write to `$w`) is read only through
        // its fresh slot: the VM need not bind it in the env or mark it
        // readonly per item (`ForLoopSpec::param_slot_only`).
        let threaded = matches!(mode, crate::ast::ForMode::Race | crate::ast::ForMode::Hyper);
        let param_slot_only = fresh_single_param.as_deref().is_some_and(|p| {
            p.chars()
                .next()
                .is_some_and(|c| c.is_alphabetic() || c == '_')
                && !threaded
                && !has_rw
                && !has_copy
                && !has_raw
                && param_def
                    .as_ref()
                    .is_none_or(|d| d.type_constraint.is_none() && !d.sigilless)
                && super::for_topic_alias::param_alias_unobservable(&loop_body, p)
        });
        if let Some(p) = &fresh_single_param {
            if param_slot_only {
                // A slot of its own hidden name, as the topic's own slot is
                // (`topic_slot_only`): no env/slot coherence rule pairs it
                // with the env's `p`, which keeps whatever an enclosing scope
                // bound there.
                let hidden = format!("__mutsu_for_param_{}", self.tmp_counter);
                self.tmp_counter += 1;
                let slot = self.alloc_fresh_local(&hidden);
                // Its readonly-ness is a fact of the slot (#19625): a method
                // call on the parameter takes a value receiver.
                if let Some(desc) = self.code.binding_descs.get_mut(slot as usize) {
                    desc.flags.note_readonly_loop_param();
                }
                self.local_map.insert(p.clone(), slot);
            } else {
                self.alloc_local(p);
            }
        }
        // A parameter that shadows a variable an enclosing scope of this chunk
        // declared gets a slot of its own too: the outer variable stays in its
        // slot, where a sub or closure over it finds it during the loop
        // (ADR-23781: a declaration is one place).
        let shadowed_by_param = param
            .as_ref()
            .filter(|p| {
                fresh_single_param.is_none()
                    && Self::is_plain_lexical_name(p)
                    && self.local_scopes.iter().any(|f| f.contains_key(p.as_str()))
                    && !super::body_scans::loop_param_slot_hazard(&loop_body)
            })
            .and_then(|p| Some((p.clone(), self.local_map.get(p.as_str()).copied()?)));
        if let Some((p, _)) = &shadowed_by_param {
            self.alloc_fresh_local(p);
        }
        let param_local = param
            .as_ref()
            .and_then(|p| self.local_map.get(p.as_str()).copied());
        // A readonly scalar loop parameter that nothing rebinds keeps one
        // binding per iteration: a closure created in the iteration may freeze
        // its value (`CompiledCode::readonly_loop_params`, filtered once the
        // chunk is final).
        if let (Some(p), Some(slot)) = (param.as_ref(), param_local)
            && !has_rw
            && !has_copy
            && !has_raw
            && !threaded
            && p.chars()
                .next()
                .is_some_and(|c| c.is_alphabetic() || c == '_')
            && !p.contains("::")
            && !super::for_topic_alias::param_rebound(&loop_body, p)
        {
            self.code
                .readonly_loop_param_candidates
                .push((crate::symbol::Symbol::intern(p), slot));
        }
        // The loop parameter rebinds the name's slot, so a call argument
        // naming it is no longer the routine's readonly parameter (#13782).
        for name in param.iter().chain(params.iter()) {
            // Nor is the slot a readonly term's alone (`my \x = 1` in an
            // earlier block): a sigilless parameter may name a container.
            if name.starts_with('\\') {
                let slot = self.local_map.get(name.as_str()).copied();
                self.note_other_term_binding(slot);
            }
            self.readonly_scalar_params.remove(name.as_str());
        }
        // A readonly single `-> $p` parameter has no container of its own: a
        // call argument `$p` in the body is a value, so an `is rw` parameter
        // refuses it at the call site (ADR-19693 D2). It is readonly for the
        // body only; after the loop the name is the enclosing binding again.
        let readonly_loop_param = param
            .as_ref()
            .filter(|p| {
                self.loop_param_is_readonly(p, has_rw || has_copy || has_raw)
                    && param_def.as_ref().is_none_or(|d| !d.sigilless)
                    && !super::for_topic_alias::param_rebound(&loop_body, p)
            })
            .cloned();
        if let Some(p) = &readonly_loop_param {
            self.readonly_scalar_params.insert(p.clone());
        }
        // The VM carries a loop parameter's type in `ForLoopSpec` for bind-time
        // checking, but the compiler's call-site provenance mask also needs to
        // know that a native loop parameter is native when it is passed to a
        // multi candidate inside the body. Keep this temporary compiler-side
        // entry scoped to the loop body so an untyped shadow cannot inherit the
        // enclosing parameter's native shape.
        let mut loop_param_types: Vec<(String, Option<String>)> = if let Some(def) = param_def
            .as_ref()
            .filter(|def| def.type_constraint.is_some())
        {
            let name = param.clone().unwrap_or_else(|| def.name.clone());
            self.boxed_native_scalars.remove(&name);
            let old = self.local_types.insert(
                name.clone(),
                def.type_constraint.clone().unwrap_or_default(),
            );
            vec![(name, old)]
        } else {
            params
                .iter()
                .zip(params_def.iter())
                .filter_map(|(name, def)| {
                    let type_constraint = def.type_constraint.as_ref()?;
                    let name = name.clone();
                    self.boxed_native_scalars.remove(&name);
                    let old = self
                        .local_types
                        .insert(name.clone(), type_constraint.clone());
                    Some((name, old))
                })
                .collect()
        };
        for name in param.iter().chain(params) {
            if !loop_param_types.iter().any(|(typed, _)| typed == name)
                && let Some(outer) = self.local_types.remove(name)
            {
                loop_param_types.push((name.clone(), Some(outer)));
            }
        }
        // A single scalar for-loop param is this compiled code's OWN
        // declaration, not something it could ever need to capture from an
        // enclosing scope -- record it so `compute_free_vars` (opcode.rs)
        // excludes it from `free_var_syms`, mirroring the `my_declared_enum_sym`
        // precedent for a `my enum`'s bareword bindings. Without this, a pure
        // body read of the param name (the loop's own binding write happens
        // inside the ForLoop opcode exec, not a compiled name-write op the
        // free-var scan recognizes) is misclassified as free and rewritten to
        // `GetUpvalue`, which resolves against whatever same-named OUTER lexical
        // this closure happened to capture -- bypassing the loop's per-iteration
        // binding entirely. A sigilless (`\v`) param hits the same path: a
        // later multi-param loop declaring the same `\v` gives the name a slot
        // the closure's name search then finds (#14594). `@`/`%`-sigil params
        // are excluded: they don't hit this GetUpvalue path the same way and
        // giving them blanket free-var immunity is unproven for this fix's
        // scope.
        if let Some(p) = param.as_ref()
            && !p.starts_with(['@', '%'])
        {
            self.code
                .for_loop_param_syms
                .insert(crate::symbol::Symbol::intern(p));
        }
        // Only an implicit-topic loop rebinds `$_`; see `ForLoopSpec::topic_local`.
        // A multi-parameter loop leaves `$_` alone (its batch travels through
        // a hidden variable), so it has no topic slot to mirror.
        let topic_loop = param.is_none() && params.is_empty();
        let mut topic_local = topic_loop
            .then(|| self.local_map.get("_").copied())
            .flatten();
        // A topic loop whose body cannot observe its topic's container
        // (#14495's allow-list: no call into user code, no closure, no write,
        // bind or capture of `$_`) reads `$_` from a slot of its own, and the
        // VM need not bind the env's `_` per item (`ForLoopSpec::topic_slot_only`).
        let topic_slot_only = topic_local.is_none()
            && topic_loop
            && !threaded
            && !has_rw
            && !has_copy
            && !has_raw
            && topic_unobservable(&loop_body);
        // A topic loop over a range literal reads `$_` from a mirror slot
        // while the env's `_` stays bound per item (`for_topic_mirror`).
        let topic_mirror = topic_local.is_none()
            && !topic_slot_only
            && topic_loop
            && !threaded
            && !has_rw
            && !has_copy
            && !has_raw
            && super::for_topic_mirror::iterable_is_range_literal(iterable)
            // The written body, phasers included: a `LAST`/`NEXT` runs where
            // the mirror slot is not the topic.
            && super::for_topic_mirror::topic_mirror_coherent(body);
        // ADR-19613 D1: a topic loop whose body reads `$_` only through the
        // compiler (`given_topic_slot::topic_slot_closed`, the `given` slice's
        // allow-list) reads it from a slot of its own, which the VM fills with
        // the element's cell when the element has one, so a callee writing
        // through its parameter still reaches the source. The VM skips the env
        // `_` insert unless the program reads lexicals by run-time name
        // (`ForLoopSpec::topic_slot_alias`). The written body, phasers
        // included: a `LAST`/`NEXT` runs where the slot is not the topic.
        let topic_slot_alias = topic_local.is_none()
            && !topic_slot_only
            && !topic_mirror
            && topic_loop
            && !threaded
            && !has_rw
            && !has_copy
            && !has_raw
            && block_callable_local.is_none()
            && super::given_topic_slot::topic_slot_closed(body, false)
            && super::given_topic_slot::topic_slot_closed(&loop_body, false);
        if topic_slot_only || topic_mirror || topic_slot_alias {
            let name = if topic_slot_alias {
                crate::symbol::wk::for_topic()
            } else {
                crate::symbol::wk::loop_topic()
            };
            let slot = self.alloc_fresh_local(name.as_str());
            self.local_map.insert("_".to_string(), slot);
            topic_local = Some(slot);
        }
        let outer_bare_topic = self.bare_for_topic;
        let item_native = self.native_item_type(iterable);
        let outer_native_views = self.native_views.clone();
        if topic_loop || param.as_deref() == Some("_") {
            self.bare_for_topic =
                (topic_loop && !has_rw && self.receiver_provably_yields_bare_items(iterable))
                    .then_some(topic_local);
        }
        let kv_mode = has_rw && Self::for_iterable_is_kv(iterable);
        // Names of the loop's multi-params whose value is written back to the
        // source each iteration. Only a *genuinely rw* param writes back: a
        // `<->` block (all params rw), a sigilless raw binding (`\a`), or a
        // param with the `is rw` trait. A plain sigil'd param (`@b` in `-> \a,
        // @b`) is NOT rw just because a sibling forced the loop into rw mode —
        // writing it back would corrupt the source (`for @e -> \a, @b {}` must
        // leave @e untouched). Non-rw slots are kept as "" so the vector stays
        // positionally aligned with the chunk (the writeback skips empty names).
        // In `.kv` mode the key param is read (not written) by the writeback, so
        // it must keep its name — leave that path on the all-names form.
        let rw_param_names: Vec<String> = if has_rw && !params.is_empty() {
            params
                .iter()
                .enumerate()
                .map(|(i, p)| {
                    let stripped = p.to_string();
                    // A slurpy binds a fresh list of the chunk's leftovers, not
                    // an element of it, so there is nothing to write back
                    // through: `for @a <-> $a, *@r { $a = ... }` must write back
                    // only `$a`. An `is copy` parameter owns its container.
                    if params_def
                        .get(i)
                        .is_some_and(|d| d.is_variadic() || d.traits.iter().any(|t| t == "copy"))
                    {
                        return String::new();
                    }
                    let per_param_rw = kv_mode
                        || rw_block
                        || params_def
                            .get(i)
                            .is_some_and(|d| d.aliases_element() || d.traits.iter().any(|t| t == "rw"))
                        // No per-param def (fallback): keep prior behavior and
                        // treat a `\`-prefixed name as rw.
                        || (params_def.get(i).is_none() && p.starts_with('\\'));
                    if per_param_rw {
                        stripped
                    } else {
                        String::new()
                    }
                })
                .collect()
        } else {
            Vec::new()
        };
        // An `is copy` parameter owns its container: nothing is written back
        // (`rw_param_names` leaves out such a one of several parameters).
        // Nor by a loop that only reads its items. They come as values then,
        // and storing them back by index would hit the wrong variable when an
        // item before it was a Slip (`for $slip, $a { @r.push($_) }`).
        let may_write_items =
            has_raw || has_rw || param.is_none() && params.is_empty() && !topic_unobservable(body);
        let source_var_names = if has_copy && params.is_empty() || !may_write_items {
            Vec::new()
        } else {
            Self::for_iterable_var_names(iterable)
        };
        let source_var_locals = self.for_source_var_locals(&source_var_names);
        let source_container_local = Self::for_iterable_source_name(iterable).and_then(|name| {
            let name = self.placeholder_name_for(&name).unwrap_or(name);
            self.local_map.get(&name).copied().or_else(|| {
                name.strip_prefix('$')
                    .and_then(|bare| self.local_map.get(bare).copied())
            })
        });
        // The slot each multi-param name resolves to BEFORE the loop (see the
        // field doc on `ForLoopSpec::multi_param_locals`), captured before
        // `bind_prefix` is compiled. `build_for_bind_stmts` declares the params,
        // so a name an enclosing scope declared gets a fresh shadow slot and
        // this outer slot is untouched; but a name that is in `local_map`
        // without an enclosing declaration (a free variable's slot) is reused
        // by the declaration, and the VM restores it from this snapshot.
        let multi_param_locals: Vec<Option<u32>> = params
            .iter()
            .map(|p| self.local_map.get(p.as_str()).copied())
            .collect();
        // A parameter with a type other than Mu or Junction takes no Junction:
        // the loop runs such a turn once for each eigenstate. `@r` and `%r`
        // ask for a role that no Junction does.
        let refuses_junction = |def: &crate::ast::ParamDef| match def.type_constraint.as_deref() {
            _ if def.is_variadic() => false,
            None => def.name.starts_with(['@', '%']),
            Some("Mu") | Some("Junction") => false,
            Some(_) => true,
        };
        let autothread_params = param_def
            .iter()
            .chain(params_def.iter().filter(|_| param_def.is_none()))
            .take(u32::BITS as usize)
            .enumerate()
            .filter(|(_, def)| refuses_junction(def))
            .fold(0, |mask, (at, _)| mask | 1 << at);
        // A multi-parameter loop's batch reaches its parameter binds (the body
        // prefix built by `build_for_bind_stmts`) through a local slot, not
        // the env (`ForLoopSpec::chunk_local`). A `race`/`hyper` loop runs the
        // body on other interpreters, which keep the by-name key.
        let chunk_local = (!params.is_empty() && !threaded && !multi_slot_params)
            .then(|| self.alloc_local("__mutsu_for_chunk"));
        // The slot-bound parameters' consecutive fresh slots, under hidden
        // names as a slot-only single parameter's (`param_slot_only`): no
        // env/slot coherence rule pairs them with the env's names, which keep
        // whatever an enclosing scope bound there. Readonly as that slot is:
        // a method call on one takes a value receiver.
        let multi_param_slot_base = multi_slot_params.then(|| {
            let base = self.code.locals.len() as u32;
            for name in params {
                let hidden = format!("__mutsu_for_mparam_{}", self.tmp_counter);
                self.tmp_counter += 1;
                let slot = self.alloc_fresh_local(&hidden);
                if let Some(desc) = self.code.binding_descs.get_mut(slot as usize) {
                    desc.flags.note_readonly_loop_param();
                }
                self.local_map.insert(name.clone(), slot);
            }
            base
        });
        let fresh_state = !is_statement_modifier || Self::loop_body_is_sole_block(&loop_body);
        let loop_idx = self
            .code
            .emit(OpCode::ForLoop(Box::new(crate::opcode::ForLoopSpec {
                fresh_state,
                param_idx,
                param_local,
                topic_local,
                topic_slot_only,
                topic_slot_alias,
                param_slot_only,
                chunk_local,
                multi_param_slot_base,
                source_container_local,
                body_end: 0,
                block_callable_local,
                label: label.clone(),
                arity,
                collect,
                threaded,
                // is_rw: param is writable (don't mark readonly)
                is_rw: has_rw || has_copy || has_raw,
                // do_writeback: actually write back modifications to the source
                do_writeback: has_rw && !has_copy,
                rw_param_names,
                kv_mode,
                source_var_names,
                source_var_locals,
                autothread_params,
                fatal_items: !collect
                    && self.loop_fatalizes_items(body)
                    && params.is_empty()
                    && !param_def.as_ref().is_some_and(|d| d.is_variadic())
                    && !explicit_zero_params,
                zero_positional_params: Self::for_zero_positional_params(
                    explicit_zero_params,
                    param,
                    params,
                    params_def,
                ),
                multi_param_names: params.to_vec(),
                lone_slurpy: matches!(
                    (params, params_def),
                    ([p], [d]) if d.is_variadic() && !Self::for_param_is_named_slurpy(p, d)
                ),
                readonly_marked_names,
                multi_param_is_copy: (0..params.len())
                    .map(|i| {
                        params_def
                            .get(i)
                            .is_some_and(|def| def.traits.iter().any(|t| t == "copy"))
                    })
                    .collect(),
                copy_param_types: param_def
                    .iter()
                    .chain(params_def)
                    .filter(|def| {
                        !def.sigilless
                            && !def.is_variadic()
                            && !def.name.starts_with(['@', '%', '&'])
                            && def.traits.iter().any(|t| t == "copy")
                    })
                    .map(|def| (def.name.clone(), def.type_constraint.clone()))
                    .collect(),
                multi_param_declared_rw: {
                    // The parser folds "some parameter says `is rw`" into
                    // `rw_block`, so `<->` is only recognisable as a block that
                    // is rw with NO per-parameter trait. (`<-> $a, $b is rw`
                    // therefore reads `$a` as plain: a rare mix, and the lax
                    // side of the rejection.)
                    let has_rw_trait =
                        |d: &crate::ast::ParamDef| d.traits.iter().any(|t| t == "rw");
                    let arrow_rw_block = rw_block && !params_def.iter().any(has_rw_trait);
                    (0..params.len())
                        .map(|i| {
                            params_def.get(i).is_some_and(|d| {
                                !d.sigilless
                                    && !d.is_variadic()
                                    && (arrow_rw_block || has_rw_trait(d))
                            })
                        })
                        .collect()
                },
                multi_param_locals,
                param_type_constraint: param_def
                    .as_ref()
                    .and_then(|d| d.pointy_type_constraint().map(str::to_string)),
                multi_param_type_constraints: (0..params.len())
                    .map(|i| {
                        params_def
                            .get(i)
                            .and_then(|d| d.pointy_type_constraint().map(str::to_string))
                    })
                    .collect(),
                loop_var_wraps_element: Self::for_iterable_wraps_pair(iterable),
                values_mode: Self::for_iterable_is_values_alias(iterable),
                // An `is raw` `$p` bound to a Scalar is the one item.
                scalar_list_source: bare_scalar && may_write_items
                    || Self::for_iterable_is_scalar_list_source(iterable),
                single_array_source: Self::for_single_array_source(iterable),
                single_array_source_local: self
                    .for_single_array_source_local(&Self::for_single_array_source(iterable)),
                body_declares_routines: Self::stmts_declare_routines(&loop_body)
                    || super::body_scans::declares_routine_in_expression(&loop_body),
                // The one item of `for $s` is the Scalar, whatever it holds.
                source_items_are_bare: !synthetic_scalar_wrap
                    && self.receiver_provably_yields_bare_items(iterable)
                    // A bare `$p` hands out the elements of what it holds.
                    || synthetic_scalar_wrap && self.is_readonly_scalar_iterable(iterable),
                source_has_bare_items: Self::list_literal_has_bare_items(iterable)
                    || has_rw && !has_copy && Self::choice_has_bare_operand(iterable)
                    || self.is_element_loop_source(iterable)
                    || Self::for_iterable_is_kv(iterable)
                    || Self::is_hyper_source(iterable),
                param_sigilless: param_def.as_ref().is_some_and(|d| d.sigilless),
                param_raw: !rw_block
                    && param_def.as_ref().is_some_and(|d| {
                        d.traits.iter().any(|t| t == "raw")
                            && !d.traits.iter().any(|t| t == "rw" || t == "copy")
                    }),
                failed_source: self.for_failed_source(iterable),
                owns_topic,
                topic_alias_unobservable: topic_unobservable(&loop_body),
            })));
        // Register sigilless for-params (`-> \v`, `-> \k, \v`) as sigilless
        // locals while compiling the body so postfix/prefix `++`/`--` on the
        // bare word (`v--`, `++v`) resolve to an in-place PostDecrement/etc. on
        // the bound env var rather than the `__mutsu_incdec_nomatch` fallback.
        // They are NOT readonly (rw aliases), so we only add them to the set,
        // not mark them.
        let sigilless_param_names: Vec<String> = if has_raw_alias {
            let mut names = Vec::new();
            let single_sigilless = param_def.as_ref().is_some_and(|def| def.sigilless);
            if let Some(p) = param.as_ref().filter(|_| single_sigilless) {
                names.push(p.strip_prefix('\\').unwrap_or(p).to_string());
            }
            for (p, def) in params.iter().zip(params_def.iter()) {
                if def.sigilless {
                    names.push(p.strip_prefix('\\').unwrap_or(p).to_string());
                }
            }
            names
        } else {
            Vec::new()
        };
        // Everything the loop binds as a term -- its sigilless parameters and
        // the synthesized `my \T` of a type capture (`-> ::T`) -- is the body's
        // and must stop naming a term key after the loop: `sub f(::T) { for
        // @types -> ::T { }; T }` reads the routine's `T` again (ADR-12441).
        let sigilless_before_loop = self.sigilless_locals.clone();
        self.sigilless_locals
            .extend(sigilless_param_names.iter().cloned());
        // Bind the loop parameters first, then hoist the body's routine
        // declarations so they capture the freshly-bound params. Hoisting makes
        // a `sub` declared later in the body visible from its beginning (Raku
        // scopes named subs to their whole lexical block); the paired registry
        // snapshot/restore in the VM (gated on `body_declares_routines`) keeps
        // them from leaking past the loop.
        // The loop parameters are lexicals of the body, never package variables.
        let for_param_mark = self.for_param_names.len();
        self.for_param_scopes
            .push((self.local_scopes.len(), for_param_mark));
        self.for_param_names
            .extend(param.iter().chain(params.iter()).cloned());
        // The loop's multi-parameters are declarations of the loop block
        // (`build_for_bind_stmts` emits them as `my`-style decls), so they are
        // declared in a frame that becomes the body's own scope frame (see
        // `pending_scope_frame`): a same-named parameter of a nested loop then
        // shadows with a fresh slot instead of landing in (and clobbering) the
        // enclosing loop's body frame, and the body's scope exit restores the
        // outer bindings. A name an ENCLOSING loop binds by name (a
        // single-param `for ... -> $i` has no slot) and that had no slot
        // before this loop must go back to that by-name binding after the
        // loop, so it is dropped from `local_map` again at the end rather than
        // left pointing at this loop's last-iteration value. (A routine's
        // outer lexical is already handled the same way by `declare_local`'s
        // cross-frame sentinel.)
        let fresh_param_names: Vec<String> = params
            .iter()
            .filter(|p| {
                !self.local_map.contains_key(*p)
                    && self.for_param_names[..for_param_mark].contains(*p)
            })
            .cloned()
            .collect();
        self.push_local_scope();
        let bind_start = self.code.ops.len();
        for s in &bind_prefix {
            self.compile_stmt(s);
        }
        // The body may bind a typed writable parameter again, to a value of
        // its type. Any other parameter hides a routine's of the same name.
        let outer_rebindable = self.rebindable_typed_params.clone();
        for def in param_def.iter().chain(params_def) {
            let writable = has_rw || def.traits.iter().any(|t| t == "copy" || t == "rw");
            match def.type_constraint.clone().filter(|_| writable) {
                Some(ty) => {
                    let slot = self.local_map.get(&def.name).copied();
                    self.rebindable_typed_params
                        .insert(def.name.clone(), (ty, slot))
                }
                None => self.rebindable_typed_params.remove(&def.name),
            };
        }
        // `-> Int $x is copy`: the loop registers the container's type
        // (`ForLoopSpec::copy_param_types`), so a store has to look it up. An
        // untyped one only settles that a typed variable of the name outside
        // the loop does not speak for it.
        for def in param_def.iter().chain(params_def) {
            if def.traits.iter().any(|t| t == "copy") {
                if def.type_constraint.is_some() {
                    self.code.poison_declared_constraint(&def.name);
                    self.keep_registered_type(bind_start, &def.name);
                } else {
                    self.code.note_untyped_declaration(&def.name);
                }
            }
        }
        self.box_copied_params(param_def.iter().chain(params_def), &loop_body);
        // The bind statements declare the parameters untyped (their type
        // travels in `ForLoopSpec`), which drops each name's `local_types`
        // entry (#21120); the body still reads a typed parameter as typed.
        for (name, _) in &loop_param_types {
            if let Some(tc) = param_def
                .as_ref()
                .filter(|def| param.as_ref().unwrap_or(&def.name) == name)
                .and_then(|def| def.type_constraint.clone())
                .or_else(|| {
                    params
                        .iter()
                        .zip(params_def.iter())
                        .find(|(p, _)| *p == name)
                        .and_then(|(_, def)| def.type_constraint.clone())
                })
            {
                self.local_types.insert(name.clone(), tc);
            }
        }
        if topic_loop {
            self.enter_native_topic(item_native);
        } else {
            self.note_native_params(
                param_def.iter().chain(params_def),
                item_native.as_ref(),
                rw_block,
            );
        }
        // The parameters the declarations above gave no slot stay by-name env
        // bindings for the whole body. A by-name read of the name after the
        // loop is the enclosing lexical again (`note_shadowed_outer_capture`,
        // #13420).
        let by_name_mark = self.by_name_for_params.len();
        for p in param.iter().chain(params.iter()) {
            if !self.local_map.contains_key(p.as_str()) {
                self.by_name_for_params.push(p.clone());
            }
        }
        // Hand the declarations to the body's frame without restoring anything
        // yet: the bindings stay visible until the body's scope exits.
        self.pending_scope_frame = self.local_scopes.pop().map(std::rc::Rc::unwrap_or_clone);
        // A `&name` loop parameter (`for @its -> &it { it |%p }`) is a lexical
        // `&it` binding for the body: a bare `it(...)` call must reach it, not a
        // same-named routine (Test::Describe's exported `it`). The frame is
        // what `amp_binding_in_active_scope` consults.
        // A single parameter given a slot is the body scope's own declaration:
        // a nested block's `my` of the name shadows it in a slot of its own
        // instead of reusing (and on exit restoring over) the parameter's.
        // So are slot-bound multi-parameters, which the signature declares
        // as the bind prefix's declarations did (`use strict` sees them).
        let slot_params: &[String] = if multi_param_slot_base.is_some() {
            params
        } else {
            &[]
        };
        for name in fresh_single_param.iter().chain(slot_params) {
            self.pending_scope_frame
                .get_or_insert_with(Default::default)
                .entry(name.clone())
                .or_insert(None);
        }
        for p in slot_params {
            if !self.code.param_bind_names.contains(p) {
                self.code.param_bind_names.push(p.clone());
            }
        }
        for name in param.iter().chain(params.iter()) {
            if name.starts_with('&') {
                self.pending_scope_frame
                    .get_or_insert_with(Default::default)
                    .entry(name.clone())
                    .or_insert(None);
            }
        }
        self.hoist_sub_decls(&loop_body, true);
        self.note_block_lexsubs(&loop_body);
        // A `for` body is its own Raku call frame; count it so a
        // `callframe`/`caller` inside sees the enclosing routine one level
        // further up (see `callframe_block_depth`).
        self.callframe_block_depth += 1;
        // Only the statement-MODIFIER form's sole block is the loop's own body
        // (cloned once per statement, so its `state` persists across
        // iterations). A sole block inside a prefix `for` body (`for ^3 { {
        // state ... } }`) is a NESTED bare block that re-clones per iteration,
        // so its per-execution ResetStateLocals must stay (raku prints 1 1 1
        // there — t/state-var-per-block-clone.t test 5).
        self.suppress_loop_block_state_reset =
            is_statement_modifier && Self::loop_body_is_sole_block(&loop_body);
        // ...and by the same token that sole block is the loop's own block,
        // supplied one element per iteration -- not a nested zero-argument one
        // (ADR-0048 D3/D6). Re-noted here because `expand_loop_phasers` rebuilt
        // the body list.
        if is_statement_modifier {
            self.note_construct_body_block_stmts(&loop_body);
        }
        // `&?BLOCK` in the inline body is the loop's own block: read it from
        // the slot holding the materialized block, so neither an enclosing
        // closure's `&?BLOCK` (a loop inside `start { }` or a block) nor a
        // `CATCH` region in the body changes what it names (#20449). Nested
        // closures compile with their own compiler and keep their own.
        let own_names = if is_statement_modifier && !Self::loop_body_is_sole_block(&loop_body) {
            super::body_scans::own_level_names(&loop_body)
        } else {
            Default::default()
        };
        let around_names = std::mem::replace(&mut self.modified_statement_names, own_names);
        let block_magic_shadowed =
            block_callable_local.map(|slot| self.local_map.insert("&?BLOCK".to_string(), slot));
        if collect {
            // The `ForLoop` opcode brackets this body with
            // `push_loop_local_scope`/`pop_loop_local_scope` just like the
            // statement form, so a `my TYPE $x` here is env-restored on exit and
            // can use the env-only scoped constraint opcode.
            let in_when_block = self.in_when_block;
            let succeed_taker = self.emit_succeed_taker_of_body(&loop_body);
            // What the last statement names is collected as its container.
            let names_container = self.copied_loop_body != body.as_ptr() as usize
                && self.collects_containers(&loop_body);
            let branch = self.rw_tail_branch;
            let block = self.rw_tail_block;
            // The source of a `:=` wants containers already.
            self.rw_tail_branch |= names_container;
            self.rw_tail_block |= names_container;
            self.compile_scope_restored_body_value(&loop_body, is_statement_modifier);
            if names_container {
                self.fuse_pass_value(&loop_body);
            }
            self.rw_tail_branch = branch;
            self.rw_tail_block = block;
            self.close_succeed_taker(succeed_taker);
            self.in_when_block = in_when_block;
            // Emitted AFTER that call, so outside the body's own `let`/`temp`
            // save frame (#7677): `exec_let_block_op` jumps the ip past
            // everything inside the frame's range, and this tag has to run.
            // Being outside it is also what the container semantics want — the
            // tag records a name whose value is read once the whole loop is
            // over, by which point every iteration's `temp` has been restored.
            //
            // A bare variable read in tail position hands back that variable's
            // CONTAINER, exactly as a tail assignment does (see the
            // `TagContainerRef` emitted by `compile_expr_assign`). Tag it so the
            // `ForLoop` opcode collects the container rather than a snapshot of
            // what it held mid-iteration.
            if let Some(name) = Self::collected_tail_container_name(&loop_body, param, params) {
                let source_slot = self.local_map.get(name.as_str()).copied();
                let name_idx = self.variable_name_constant(&name);
                self.code
                    .emit(OpCode::TagContainerRef(name_idx, source_slot));
            }
        } else {
            self.for_modifier_call = is_statement_modifier
                && matches!(&loop_body[..], [Stmt::Expr(Expr::CallOn { .. })]);
            self.compile_scope_restored_loop_body(&loop_body, body, is_statement_modifier);
            self.for_modifier_call = false;
        }
        self.modified_statement_names = around_names;
        match block_magic_shadowed {
            Some(Some(previous)) => {
                self.local_map.insert("&?BLOCK".to_string(), previous);
            }
            Some(None) => {
                self.local_map.remove("&?BLOCK");
            }
            None => {}
        }
        if let Some(p) = &readonly_loop_param {
            self.readonly_scalar_params.remove(p.as_str());
        }
        self.rebindable_typed_params = outer_rebindable;
        for (name, old) in loop_param_types {
            if let Some(old) = old {
                self.local_types.insert(name, old);
            } else {
                self.local_types.remove(&name);
            }
        }
        self.callframe_block_depth -= 1;
        self.for_param_names.truncate(for_param_mark);
        self.for_param_scopes.pop();
        self.by_name_for_params.truncate(by_name_mark);
        self.sigilless_locals = sigilless_before_loop;
        self.code.patch_loop_end(loop_idx);
        if fresh_state {
            self.scope_once_sites(loop_idx);
        }
        // A body that pushed no frame of its own leaves the declarations
        // parked; close them here so they neither leak into the next scope
        // nor keep shadowing after the loop.
        if let Some(frame) = self.pending_scope_frame.take() {
            self.local_scopes.push(std::rc::Rc::new(frame));
            self.pop_local_scope();
        }
        for s in &post_stmts {
            self.compile_stmt_of_sunk_block(s);
        }
        for name in &fresh_param_names {
            if let Some(slot) = self.local_map.remove(name) {
                self.retired_loop_param_slots.insert(name.clone(), slot);
            }
        }
        if let Some(name) = &fresh_single_param
            && let Some(slot) = self.local_map.remove(name)
            // A hidden-name slot is not reused for a later declaration of the
            // name: that one pairs with the env's binding.
            && !param_slot_only
        {
            self.retired_loop_param_slots.insert(name.clone(), slot);
        }
        if let Some((name, outer)) = shadowed_by_param {
            self.local_map.insert(name, outer);
        }
        // So do slot-bound multi-parameters' hidden slots: after the loop the
        // names are the enclosing bindings again.
        if multi_param_slot_base.is_some() {
            for name in params {
                self.local_map.remove(name.as_str());
            }
        }
        self.bare_for_topic = outer_bare_topic;
        self.native_views = outer_native_views;
        // The loop's own topic slot ends with the body: a `$_` after the loop
        // is the enclosing topic, read by name again.
        if topic_slot_only || topic_mirror || topic_slot_alias {
            self.local_map.remove("_");
        }
        // Restore the single named loop param after the post (LAST) phasers ran.
        // The ForLoop opcode deferred this restore (pushing its saved binding)
        // so the phasers could still see the param at its final value. Emit
        // whenever a single named param exists, mirroring the VM's save
        // condition so push/pop stay balanced.
        if param.is_some() {
            self.code.emit(OpCode::RestoreForParam);
        }
    }
}
