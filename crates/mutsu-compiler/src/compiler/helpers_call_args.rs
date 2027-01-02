use super::*;
use crate::ast::{CallArg, make_anon_sub};
use crate::symbol::Symbol;
use crate::value::{RegexLitValueExt, ValueView};

impl Compiler {
    /// Compile the single operand of `return-rw` so that it yields a *container*
    /// rather than a decontainerized value.
    ///
    /// An `is rw` routine's contract is that it hands its caller something
    /// writable; `sub g(\c) is rw { return-rw c<a> }; g(%h) = 1` must write the
    /// element of the caller's `%h`. A subscript is therefore compiled in the
    /// same container-producing mode a `:=` bind RHS uses
    /// (`scalar_bind_autovivify` + `bind_terminal`), which promotes the element
    /// to its shared `ContainerRef` cell (or hands back a deferred
    /// `HashEntryRef` for a not-yet-existent hash key, so the eventual write
    /// autovivifies the path). `assign_lvalue_container` at the call site writes
    /// through whichever of those comes back.
    ///
    /// A plain scalar lexical operand (ADR-0059 Slice 2) is compiled to the
    /// variable's *shared cell* (`WrapVarRef` + `CaptureVarCell`, the same
    /// capture a List literal element gets), so `sub f() { return-rw $v }` hands
    /// the caller `$v`'s container. Ordinary reads of the result decontainerize
    /// at the usual chokepoints (`GetLocal`'s `into_deref`, element reads), so
    /// `my $x = f()` still observes a value; only a binding (`my $r := f()`) or
    /// an element write through a returned list keeps the container.
    ///
    /// An inline declaration operand (`return-rw my $x = 1`) is the same shape
    /// once the declaration has run: the value is on the stack and the local
    /// slot exists, so the identical two-op tail boxes that slot. The cell
    /// outlives the callee frame because it is a GC'd `Gc<crate::value::ContainerCell>`, not a
    /// frame reference.
    // ast-walkers: allow -- code generation: emits ops while it descends, it asks no question
    pub(super) fn compile_return_rw_arg(&mut self, arg: &Expr) {
        if !self.rw_tail_shape_is_container(arg) {
            self.compile_expr(arg);
            return;
        }
        let source = self
            .symbolic_container_source(arg)
            .or_else(|| self.assigned_element_source(arg))
            .or_else(|| self.assigned_scalar_source(arg));
        let arg = source.as_ref().unwrap_or(arg);
        if matches!(arg.peel_parens(), Expr::Binary { .. })
            && self.compile_container_choice(arg, Self::compile_return_rw_arg)
        {
            return;
        }
        if Self::is_outer_entry(arg) {
            self.compile_outer_entry_cell(arg);
            return;
        }
        let saved_rw = self.rw_return_operand;
        self.rw_return_operand = true;
        match arg {
            // A `.map` block's tail subscript (#16919): the receiver and the
            // index are read as ordinary values (the subscript is not a bind),
            // and only the final element read may hand back the container.
            Expr::Index { .. } if self.rw_tail_elems_only || self.rw_tail_block => {
                let saved_av = std::mem::replace(&mut self.scalar_bind_autovivify, false);
                let saved_terminal = std::mem::replace(&mut self.bind_terminal, false);
                self.tail_raw_receiver = self.rw_tail_block;
                self.compile_expr(arg);
                self.tail_raw_receiver = false;
                self.scalar_bind_autovivify = saved_av;
                self.bind_terminal = saved_terminal;
                if let Some(at) = self.last_value_op()
                    && let last = &mut self.code.ops[at]
                    && let OpCode::Index { is_positional } = *last
                {
                    *last = OpCode::IndexTailElem { is_positional };
                }
            }
            Expr::Index { .. } | Expr::MultiDimIndex { .. } => {
                let saved_av = self.scalar_bind_autovivify;
                let saved_terminal = self.bind_terminal;
                let saved_raw_list_elem = self.raw_list_elem_terminal;
                self.scalar_bind_autovivify = true;
                self.bind_terminal = true;
                // The caller writes through whatever comes back, so an
                // immutable `List`'s scalar element must arrive raw: rakudo
                // refuses `sub g(\c) is rw { return-rw c[0] }; g((1, 2)) = 9`
                // with "Cannot modify an immutable Int (1)", where promoting the
                // element to a private cell made the write silently succeed and
                // reach nobody (`Crane::In`'s `Positional:D` descent, and hence
                // `Crane.set` on an immutable `List`).
                self.raw_list_elem_terminal = true;
                self.compile_expr(arg);
                self.scalar_bind_autovivify = saved_av;
                self.bind_terminal = saved_terminal;
                self.raw_list_elem_terminal = saved_raw_list_elem;
            }
            Expr::Grouped(inner) => {
                self.rw_return_operand = saved_rw;
                self.compile_return_rw_arg(inner);
            }
            // `{ $c ?? $_ !! 0 }`, `{ $_ || 0 }`: each arm is a tail of its own.
            choice if self.rw_tail_block && self.is_container_choice(choice) => {
                self.rw_return_operand = saved_rw;
                self.compile_container_choice(choice, |c, arm| {
                    // The body of a loop is a tail in the middle of its routine.
                    if !c.rw_tail && c.names_tail_container(arm) {
                        c.compile_return_rw_arg(arm);
                    } else {
                        c.compile_routine_tail_expr(arm);
                    }
                });
            }
            // `$flag ?? c<x> !! c<y>`: the condition is an ordinary value read;
            // each arm is itself a location the routine may hand back, so both
            // compile in container mode (raku: an `is rw` routine whose tail is
            // a ternary over two elements assigns through the taken branch).
            Expr::Ternary {
                cond,
                then_expr,
                else_expr,
            } => {
                self.rw_return_operand = saved_rw;
                self.exempt_condition(cond);
                self.compile_expr(cond);
                self.rw_return_operand = true;
                let jump_else = self.code.emit(OpCode::JumpIfFalse(0));
                self.compile_return_rw_arg(then_expr);
                let jump_end = self.code.emit(OpCode::Jump(0));
                self.code.patch_jump(jump_else);
                self.compile_return_rw_arg(else_expr);
                self.code.patch_jump(jump_end);
            }
            // `method acc is rw { $!v }`: the tail names the *attribute's*
            // storage, and a method frame reads it out of a seeded local slot
            // whose cell would be disconnected from the instance. Emit the
            // op that promotes `self`'s own attribute slot instead — the same
            // promotion a public accessor read gets in `:=` context, so the
            // two spellings name one container (see `OpCode::AttrContainerRef`).
            Expr::Var(name) if Self::rw_tail_attribute_name(name).is_some() => {
                self.compile_expr(arg);
                let attr = Self::rw_tail_attribute_name(name).expect("checked above");
                let idx = self.code.add_constant(Value::str(attr));
                self.code.emit(OpCode::AttrContainerRef(idx));
            }
            // `$.w` is `$(self.w)`: the container of an `is rw` attribute.
            Expr::Var(name) if Self::is_dot_twigil_scalar(name) => {
                self.compile_expr(arg);
                self.emit_wrap_var_ref(name);
            }
            // `method table is rw { $!table //= compute() }`: the assignment
            // evaluates to the attribute's container, so run it for its effect
            // and hand back `$!table` itself.
            Expr::CompoundAssign { target, .. } if matches!(target.as_ref(), Expr::Var(name) if Self::rw_tail_attribute_name(name).is_some()) =>
            {
                self.compile_expr(arg);
                self.code.emit(OpCode::Pop);
                self.compile_return_rw_arg(target);
            }
            // `sub f() is rw { $obj.acc }`: a public `is rw` auto-accessor
            // names the attribute's Scalar, so the rw routine hands that
            // container back (raku: `f() = 4` writes `$obj.acc`). The request
            // is the same `MarkAccessorRefContext` a `:=` bind RHS emits; its
            // consumer (`try_fast_accessor_read`'s `want_ref` branch, or the
            // wrapped-accessor terminal) answers with the promoted attribute
            // cell only for a zero-argument read of a public `is rw` scalar
            // accessor and hands every other callee's value back unchanged.
            Expr::MethodCall {
                args,
                modifier: None,
                ..
            } if (args.is_empty() || Self::is_element_method_call(arg))
                && self.return_rw_container_name(arg).is_none() =>
            {
                self.compile_expr(arg);
                self.mark_trailing_method_call_as_accessor_ref();
            }
            // `try { $z }`, `do { $z }`, `($z if $c)`, `quietly $z`: the tail of
            // the block or the statement.
            block
                if matches!(block, Expr::Try { .. } | Expr::DoBlock { label: None, .. })
                    || Self::answers_through_statement(block) =>
            {
                self.rw_return_operand = saved_rw;
                self.compile_bind_through_block(arg, false, false);
            }
            _ => {
                let cell_name = self.return_rw_container_name(arg);
                // A readonly `$` parameter operand has no container to hand
                // out (#11108); flag its value for the call assignment.
                let readonly_param = Self::scalar_container_alias_name(arg)
                    .is_some_and(|n| self.is_readonly_scalar_param(n));
                self.compile_expr(arg);
                // The parameter is a value also where a closure that outlives
                // its routine hands it out, and nothing there would say so.
                if let Some(name) = cell_name.filter(|_| !readonly_param) {
                    self.emit_wrap_var_ref(&name);
                    self.code.emit(OpCode::CaptureVarCell);
                } else if let Expr::Var(name) = arg.peel_parens()
                    && Self::is_dynamic_scalar(name)
                    && !self.rw_tail_elems_only
                {
                    self.emit_dynamic_variable_cell(name);
                }
                if readonly_param {
                    self.code.emit(OpCode::MarkReadonlyRwTail);
                }
            }
        }
        self.rw_return_operand = saved_rw;
    }

    /// Whether `name`, the name of an `Expr::Var`, is a dynamic variable's
    /// (`$*q`).
    // Cost: O(1).
    pub(super) fn is_dynamic_scalar(name: &str) -> bool {
        name.len() > 1 && name.starts_with('*')
    }

    /// The bare attribute name a `$!attr` rw-tail exposes (`v` for `$!v`).
    ///
    /// The parser spells `$!v` as `Expr::Var("!v")`. Deliberately narrow: only
    /// the `$` sigil (an `@!a` / `%!h` tail is `ArrayVar` / `HashVar`, whose
    /// value is already a shared container reached by its own accessor path),
    /// and only a plain identifier after the twigil, so nothing else that
    /// happens to start with `!` is boxed.
    pub(super) fn rw_tail_attribute_name(name: &str) -> Option<String> {
        let rest = name.strip_prefix('!')?;
        let first = rest.chars().next()?;
        let plain = (first.is_ascii_alphabetic() || first == '_')
            && rest
                .chars()
                .all(|c| c.is_ascii_alphanumeric() || c == '_' || c == '-');
        plain.then(|| rest.to_string())
    }

    /// The lexical name a `return-rw` operand denotes the *container* of, when
    /// that container is a plain scalar variable's own cell: a bare `$v` (or
    /// `$v.item`, which Raku defines as handing the invocant's container back),
    /// and an inline `my $x = ...` declaration, whose slot is live by the time
    /// the operand's value reaches the stack.
    ///
    /// A **sigilless** lexical (`sub f(\x) is raw { x }`, `my \y := ...`) names
    /// the same kind of storage location a `$`-sigiled one does, but the parser
    /// gives it `Expr::BareWord` rather than `Expr::Var` — a bareword is also
    /// how a type name, an enum value and a listop-less call are spelled, so it
    /// is only a container reference when it actually names a sigilless binding
    /// visible to the frame being compiled. The compiler's local and enclosing
    /// sigilless sets record that distinction, so consult them rather than
    /// guessing from the spelling.
    ///
    /// Deliberately NOT folded into `scalar_container_alias_name`: that is an
    /// associated function, and only the sigilless-binding probes here can tell
    /// a sigilless *variable* from the type name / enum value / listop-less call
    /// a bareword otherwise spells.
    pub(super) fn sigilless_local_container_name(&self, arg: &Expr) -> Option<String> {
        let Expr::BareWord(name) = arg else {
            return None;
        };
        // The binding's storage key is its term key (ADR-12441).
        (Self::is_plain_lexical_name(name) && self.names_sigilless_binding(name))
            .then(|| crate::term_names::term_key(name))
    }

    /// Whether a bareword names an in-scope lexical term -- a sigilless
    /// binding of this or an enclosing frame, or a `constant` -- rather than a
    /// type, package or not-yet-declared listop.
    pub(super) fn bareword_is_lexical_term(&self, name: &str) -> bool {
        self.sigilless_locals.contains(name)
            || self.enclosing_sigilless.contains(name)
            || self.constant_vars_in_scope.contains(name)
            || self.constant_value(name).is_some()
    }

    /// The bare `$` of `method m is rw { $ }` is the implicit `state` variable
    /// `__ANON_STATE#<id>__` (a real per-closure cell, unlike the method frame's
    /// reserved `__ANON_STATE#` slot that aliases `self`), so it is a location
    /// the rw routine can hand back.
    // Cost: O(n), n = name length.
    fn is_minted_anon_state_name(name: &str) -> bool {
        name.strip_prefix("__ANON_STATE#")
            .and_then(|r| r.strip_suffix("__"))
            .is_some_and(|id| !id.is_empty() && id.bytes().all(|b| b.is_ascii_digit()))
    }

    /// Deliberately narrow. `@`/`%`/`&`-sigiled names, twigils, attributes and
    /// package-qualified names are excluded: their containers are reached by
    /// their own machinery, and boxing them into a scalar cell here would leak a
    /// `ContainerRef` past the consumers that only decontainerize at the scalar
    /// chokepoints.
    pub(super) fn return_rw_container_name(&self, arg: &Expr) -> Option<String> {
        let arg = arg.peel_parens();
        if let Some(name) = Self::scalar_container_alias_name(arg)
            && (Self::is_plain_lexical_name(name)
                || Self::is_minted_anon_state_name(name)
                // What `$o.a = 4` stored into (`assigned_scalar_source`).
                || crate::ast::call_result::is_call_result_name(name)
                // A Block's bare `{ $_ }` tail hands back the topic's container,
                // and so does `do { 1; $_ }` where a container is wanted.
                || (name == "_"
                    && (self.rw_tail_block || self.raw_default_tail || self.rw_return_operand)))
        {
            return Some(name.to_string());
        }
        if let Some(name) = self.sigilless_local_container_name(arg) {
            return Some(name);
        }
        if let Expr::DoStmt(stmt) = arg
            && let Stmt::VarDecl { name, .. } = stmt.as_ref()
            && Self::is_plain_lexical_name(name)
        {
            return Some(name.clone());
        }
        None
    }

    /// Tag the element container a subscript just left on the stack as the
    /// source of a bind, so the store sees one.
    // Cost: O(1).
    fn emit_bind_index_tag(&mut self) {
        let tmp = format!("__mutsu_bind_index_ref_{}", self.code.constants.len());
        let name_idx = self.code.add_constant(Value::str(tmp));
        self.code
            .emit(OpCode::wrap_var_ref(name_idx, crate::opcode::NOT_A_LOCAL));
    }

    /// Compile a subscript call argument as the element's container, for the
    /// lvalue chain of a `return-rw` operand (see `rw_return_operand`). This is
    /// the single-dimension twin of the `MultiDimIndexBindRef` argument path
    /// above: the element is promoted to its shared `ContainerRef` cell (a
    /// missing hash key yields the deferred `HashEntryRef` token instead, so a
    /// read is still non-vivifying), and a `\raw` / `is rw` parameter binds that
    /// container rather than a value snapshot. Without it the recursive descent
    /// of a path-addressing routine writes into a detached copy.
    pub(super) fn compile_rw_chain_index_arg(&mut self, arg: &Expr) {
        let saved_av = self.scalar_bind_autovivify;
        let saved_terminal = self.bind_terminal;
        self.scalar_bind_autovivify = true;
        self.bind_terminal = true;
        self.compile_expr(arg);
        self.scalar_bind_autovivify = saved_av;
        self.bind_terminal = saved_terminal;
    }

    /// The subscript `element` as its container, or as the bare item of a list
    /// that holds none.
    // Cost: O(n), n = AST nodes of `element`.
    pub(super) fn compile_index_element(&mut self, element: &Expr) {
        let saved_raw_list_elem = std::mem::replace(&mut self.raw_list_elem_terminal, true);
        self.compile_rw_chain_index_arg(element);
        self.raw_list_elem_terminal = saved_raw_list_elem;
    }

    pub(super) fn is_normalized_stmt_call_name(name: &str) -> bool {
        matches!(
            name,
            "shift"
                | "pop"
                | "push"
                | "unshift"
                | "append"
                | "prepend"
                | "splice"
                | "undefine"
                | "VAR"
                | "indir"
        ) || super::compile_inputs::is_imported_function(name)
    }

    pub(super) fn rewrite_stmt_call_args(name: &str, args: &[CallArg]) -> Vec<CallArg> {
        let rewrites_needed = matches!(
            name,
            "lives-ok"
                | "dies-ok"
                | "exits-ok"
                | "throws-like"
                | "warns-like"
                | "doesn't-warn"
                | "is_run"
        );
        if !rewrites_needed {
            return args.to_vec();
        }
        let mut positional_index = 0usize;
        args.iter()
            .map(|arg| match arg {
                CallArg::Positional(expr) => {
                    let rewritten = if matches!(
                        name,
                        "lives-ok"
                            | "dies-ok"
                            | "exits-ok"
                            | "throws-like"
                            | "warns-like"
                            | "doesn't-warn"
                    ) && positional_index == 0
                    {
                        match expr {
                            Expr::Block(body) => make_anon_sub(body.clone()),
                            _ => expr.clone(),
                        }
                    } else if name == "is_run" && positional_index == 1 {
                        Self::rewrite_hash_block_values(expr)
                    } else {
                        expr.clone()
                    };
                    positional_index += 1;
                    CallArg::Positional(rewritten)
                }
                CallArg::Named { name, value, form } => CallArg::Named {
                    name: name.clone(),
                    value: value.clone(),
                    form: *form,
                },
                CallArg::Slip(expr) => CallArg::Slip(expr.clone()),
                CallArg::Invocant(expr) => CallArg::Invocant(expr.clone()),
            })
            .collect()
    }

    /// Rewrite block values inside a hash literal to anonymous subs.
    /// Used for `is_run`'s expectation hash: `{ out => { ... } }`.
    pub(super) fn rewrite_hash_block_values(expr: &Expr) -> Expr {
        if let Expr::Hash(pairs, spelling) = expr {
            let rewritten_pairs = pairs
                .iter()
                .map(|(name, value)| {
                    let rewritten_value = value.as_ref().map(|v| {
                        if let Expr::Block(body) = v {
                            make_anon_sub(body.clone())
                        } else {
                            v.clone()
                        }
                    });
                    (name.clone(), rewritten_value)
                })
                .collect();
            Expr::Hash(rewritten_pairs, *spelling)
        } else {
            expr.clone()
        }
    }

    pub(super) fn has_phasers(stmts: &[Stmt]) -> bool {
        stmts
            .iter()
            .any(|s| matches!(s, Stmt::Phaser { kind, .. } if matches!(kind, PhaserKind::Enter | PhaserKind::Leave | PhaserKind::Keep | PhaserKind::Undo | PhaserKind::First | PhaserKind::Next | PhaserKind::Last | PhaserKind::Pre | PhaserKind::Post)))
    }

    /// Check if a block body contains placeholder variables ($^a, $^b, etc.)
    /// that belong to the block itself — the same parameters
    /// `collect_placeholders_shallow` gives the closure it then compiles, so
    /// the two answers cannot disagree.
    // Cost: O(n log n), n = size of `stmts` (the collector sorts its names).
    pub(super) fn has_block_placeholders(stmts: &[Stmt]) -> bool {
        !crate::ast::collect_placeholders_shallow(stmts).is_empty()
    }

    /// A closure passed as a **method argument** escapes the creating frame.
    ///
    /// The callee decides whether the closure is invoked immediately or stored,
    /// and the caller cannot know which — `$reg.register({ $c++ })` keeps it
    /// alive long after the call returns. Raku closes over *containers*, so any
    /// captured-and-mutated local a stored closure names must be a shared
    /// `ContainerRef` cell; snapshotting it by value makes two closures over the
    /// same `my $c` disagree about its value (see
    /// `t/closure-arg-shares-its-captured-container.t`), which is the shape a
    /// Cro `route { my $i; get -> { $i++ } }` counter has.
    ///
    /// This used to be an allowlist (`then`/`tap`/`act`/`start`); everything else
    /// was classified non-escaping as a boxing-cost guard (#2746).
    pub(super) fn method_escapes_closure_args(_name: &str) -> bool {
        true
    }

    /// Whether an argument is a **closure literal** written at the call site.
    ///
    /// Only such an argument is compiled in an escaping position. Marking the
    /// whole argument list escaping instead costs 2.2x on
    /// `sub foo () { $ = 42 }; for ^2000000 { $ = foo }`
    /// (roast S04-declarations/state.t, which then times out under parallel
    /// load): `escaping_position` is read at EVERY closure-creation op compiled
    /// anywhere inside the argument expression, so a non-closure argument
    /// silently promoted unrelated inner blocks. The escape claim is about the
    /// literal the callee might store, and this is exactly that literal.
    /// Compile a variable trait's argument (`my @a is circ(ARG)`).
    ///
    /// A custom trait may retain its argument (for example a callable used to
    /// parameterize a role), so a closure literal captures mutated outer
    /// lexicals by shared cell. A `$` variable argument (`is circ($q)`, `is
    /// circ(my $)`) reaches the handler as its Scalar container, so an `is
    /// raw` named parameter sees `.VAR.^name eq 'Scalar'`, as in Rakudo
    /// (#22442).
    pub(super) fn compile_var_trait_arg(&mut self, arg: &Expr) {
        let escaping = Self::is_closure_literal_arg(arg);
        self.with_escape(escaping, |s| s.compile_expr(arg));
        if let Some(var) = Self::trait_arg_scalar_name(arg) {
            self.code.emit(OpCode::Pop);
            let local_idx = self.local_map.get(var.as_str()).copied();
            let name_idx = self.variable_name_constant(&var);
            self.code.emit(OpCode::GetScalarContainer {
                name_idx,
                local_idx,
            });
        }
    }

    /// The scalar a variable trait's argument names, when the argument is a
    /// bare `$` variable (`is circ($q)`) or a `$` declaration (`is circ(my
    /// $)`): the handler then receives that variable's container.
    fn trait_arg_scalar_name(arg: &Expr) -> Option<String> {
        let name = match arg {
            Expr::Var(name) => name,
            Expr::DoStmt(stmt) => match stmt.as_ref() {
                // A constant has no container; its value is the argument.
                Stmt::VarDecl {
                    name,
                    constant: None,
                    ..
                } => name,
                _ => return None,
            },
            _ => return None,
        };
        (!name.starts_with(['@', '%', '&', '*', '!', '.', '?', '^', '=']) && !name.contains("::"))
            .then(|| name.clone())
    }

    pub(super) fn is_closure_literal_arg(arg: &Expr) -> bool {
        // `my sub (|c) { ... }` written as an argument parses to a `do`
        // around the anonymous routine; it is the same literal (#12803).
        let arg = match arg {
            Expr::DoStmt(stmt) => match stmt.as_ref() {
                Stmt::Expr(inner) => inner,
                _ => arg,
            },
            _ => arg,
        };
        matches!(
            arg,
            Expr::Block(_)
                | Expr::AnonSub { .. }
                | Expr::AnonSubParams { .. }
                | Expr::Lambda { .. }
                // ADR-0033: a Whatever-curried argument (`.grep(* > $x)`) is a
                // closure literal written at the call site exactly like a
                // hand-written one — it just hasn't been expanded into its
                // `Lambda`/`AnonSubParams` form yet (that happens when this
                // argument itself gets compiled).
                | Expr::WhateverCurry(..)
        ) || Self::is_topic_reading_regex(arg)
    }

    /// Whether `arg` is a regex literal whose pattern may read `$_`
    /// (`m('xb', /"x{.value}"/)`): the callee matches it, but the `$_` is the
    /// one of the scope the literal is written in (#23607), so it is captured
    /// as a closure's would be. A pattern that cannot read `$_` keeps the
    /// cheaper plain load.
    // Cost: O(n), n = pattern length.
    fn is_topic_reading_regex(arg: &Expr) -> bool {
        let value = match arg {
            Expr::Literal(v) => v.to_value(),
            Expr::RegexLiteral { value, .. } => value.to_value(),
            _ => return false,
        };
        let pattern = match value.view() {
            ValueView::Regex(p) => p.to_string(),
            ValueView::RegexWithAdverbs(a) => a.pattern.to_string(),
            _ => return false,
        };
        ["$_", "$(", "@(", "{", "$."]
            .iter()
            .any(|s| pattern.contains(s))
    }

    /// Strip a fat-arrow named-argument wrapper (`key => value`) down to the
    /// value expression, so a closure literal named argument (`now => { $x }`)
    /// is recognized by [`Self::is_closure_literal_arg`] the same way a positional
    /// one is. Every call-argument-escaping check must unwrap through this
    /// (not just re-match `Expr::Binary { op: FatArrow, .. }` locally) so the
    /// function-call and method-call compile paths cannot drift apart again.
    // Cost: O(p), p = the parentheses around the pair.
    pub(super) fn unwrap_named_arg_value(arg: &Expr) -> &Expr {
        // `Map.new((a => { $x }))`: a pair handed over as data. Parentheses
        // around anything else stay: `ok (\$x = 1)` is told by them.
        let mut inside = arg;
        while let Expr::Grouped(inner) | Expr::PositionalPair(inner) = inside {
            inside = inner;
        }
        match inside {
            Expr::Binary {
                op: TokenKind::FatArrow,
                right,
                ..
            } => right.as_ref(),
            _ => arg,
        }
    }

    /// If `arg` is a direct private/public attribute read (`$!v`/`$.v`,
    /// compiled by `compile_expr` as a bare `Expr::Var`), follow the
    /// `GetLocal` it just emitted with [`OpCode::ResolveAttrRwCandidate`], so
    /// a runtime `MarkRwArgRefContext`/`MarkRwArgRefContextCallee` marker —
    /// emitted right after this call by `is_accessor_shaped_arg`-gated
    /// callers, landing between the two ops via `insert_accessor_ref_marker`
    /// — has an op to honor: an `is rw`/`is raw` callee parameter at this
    /// position then aliases the attribute's OWN shared cell, rather than
    /// losing (or, worse, misdirecting onto the callee's own same-named
    /// attribute) the writeback (#8904). Called right after `compile_expr(arg)`
    /// at every argument-compile site; a no-op for every other argument shape.
    ///
    /// Declines when the last op is not `GetLocal` (a `$.attr` public accessor
    /// compiles to a `CallMethod`, not a `Var` read — see `compile_expr_var` —
    /// so it is already covered by the accessor-call producer instead).
    pub(super) fn maybe_promote_attr_arg_read(&mut self, arg: &Expr) {
        let (sigil, name) = match arg.peel_parens() {
            Expr::Var(name) => ("", name),
            // `&!cb`, whose name carries no sigil here.
            Expr::CodeVar(name) => ("&", name),
            _ => return,
        };
        let Some((bare, _)) = crate::value::attr_twigil_base(name) else {
            return;
        };
        if !matches!(
            self.code.ops.last(),
            Some(OpCode::GetLocal(_) | OpCode::GetCodeVar(_))
        ) {
            return;
        }
        let name_idx = self.code.add_constant(Value::str(format!("{sigil}{bare}")));
        self.code.emit(OpCode::ResolveAttrRwCandidate(name_idx));
    }

    /// Compile a method call argument.
    pub(super) fn compile_method_arg(&mut self, arg: &Expr) {
        self.compile_method_arg_with_escape(arg, false);
    }

    /// Like [`Self::compile_method_arg`] but lets the caller force the closure
    /// argument into an escaping position (for supply-consuming methods; see
    /// [`Self::method_escapes_closure_args`]).
    /// The name of a plain scalar `my $x ...` declaration written directly as
    /// a call argument (the shape that wants its own lexical slot).
    pub(super) fn method_arg_decl_slot_name(arg: &Expr) -> Option<String> {
        // `:key(my $x)` declares the same variable as the bare argument, and
        // a closure passed beside it (`f :deps(my $d), { ... $d ... }`) must
        // share its slot's cell with the callee's writes (#16121).
        let arg = match arg {
            Expr::Binary {
                op: crate::token_kind::TokenKind::FatArrow,
                right,
                ..
            } => right.as_ref(),
            other => other,
        };
        if let Expr::DoStmt(stmt) = arg
            && let Stmt::VarDecl {
                name,
                is_our: false,
                constant,
                ..
            } = stmt.as_ref()
            && !name.starts_with(['@', '%', '&'])
            && !name.starts_with("__ANON")
            && !constant.is_some()
        {
            Some(name.clone())
        } else {
            None
        }
    }

    /// Run `compile` (which compiles the call argument `arg`) with the
    /// lexical-slot request for an inline scalar declaration passed as that
    /// argument (`f(my $x = 5)`, `f((my $x = 5))`, `nqp::isle_i((my int $c =
    /// ...), 92)`): the declaration takes a real local slot, like the
    /// statement form. The written parentheses do not change it. Without the
    /// slot every later read and write of the name is an env operation
    /// (~6 by-name operations per evaluation of `(my int $code = ...)`,
    /// #14774).
    pub(super) fn with_call_arg_decl_slot<R>(
        &mut self,
        arg: &Expr,
        compile: impl FnOnce(&mut Self) -> R,
    ) -> R {
        let decl_arg = match arg {
            Expr::Grouped(inner) if matches!(inner.as_ref(), Expr::DoStmt(_)) => inner.as_ref(),
            other => other,
        };
        let call_arg_decl = Self::method_arg_decl_slot_name(decl_arg)
            .filter(|name| !self.promoted_expr_decl_names.contains(name));
        let inserted = call_arg_decl
            .as_ref()
            .is_some_and(|name| self.call_arg_decl_slots.insert(name.clone()));
        let result = compile(self);
        if inserted && let Some(name) = call_arg_decl.as_ref() {
            self.call_arg_decl_slots.remove(name);
        }
        result
    }

    pub(super) fn compile_method_arg_with_escape(&mut self, arg: &Expr, escaping: bool) {
        let arg = Self::peel_assign_parens(arg);
        // A method argument is normally passed to the callee, not stored in the
        // caller frame, so a closure argument is conservatively NON-escaping
        // (the #2746 guard). `tap`/`act` override this with `escaping = true`.
        // A Pair the argument builds, at its top level or nested in it, keeps
        // its value's container like the same expression outside a call does
        // (S02:1704).
        self.with_escape(escaping, |s| {
                // An `AssignExpr` in argument position is always a real
                // assignment, evaluating to the assigned value
                // (`@r.push($x += 5)` pushes the assigned value, not a Pair).
                // This used to special-case a sigilless `name` as a named-arg
                // sugar (`foo(arg = 1)` -> `:arg(1)`), but raku itself rejects
                // a bareword assignment target as a parse error, and
                // `AssignExpr.name` never carries the `$` sigil for a genuine
                // scalar target (only `@`/`%` targets get one prepended) -- so
                // that check could never actually distinguish the two shapes
                // and instead misfired on every real `$x = ...`/`$x += ...`
                // argument. See todo/tickets/compound-assign-as-call-argument-yields-pair.md.
                // ADR-0021 I2/I3: a bareword-keyed fat-arrow (or colonpair,
                // same AST shape) written directly as this argument mints
                // the named-argument flavour, not the data default.
                if matches!(arg, Expr::Binary { op, .. } if *op == crate::token_kind::TokenKind::FatArrow)
                {
                    s.mint_named_pair = true;
                }
                // An inline scalar declaration passed directly to a method
                // takes a real lexical slot, like the plain-call form: an
                // env-only store lets a closure over it resolve the name to
                // a later same-named declaration's slot (#12282).
                let call_arg_decl = Self::method_arg_decl_slot_name(arg)
                    .filter(|name| !s.promoted_expr_decl_names.contains(name));
                let inserted = call_arg_decl
                    .as_ref()
                    .is_some_and(|name| s.call_arg_decl_slots.insert(name.clone()));
                s.compile_arg_expr(arg);
                if inserted && let Some(name) = call_arg_decl.as_ref() {
                    s.call_arg_decl_slots.remove(name);
                }
                s.maybe_promote_attr_arg_read(arg);
                if Self::needs_decont(arg) {
                    s.code.emit(OpCode::Decont);
                }
        });
        // ADR-0021 (argument named-ness is a call-site property): named-ness
        // is decided by call-site syntax, not by what flavour of Pair the
        // argument expression happens to evaluate to. The function-call path
        // (`compile_call_arg_with_escape`, below) already normalizes every
        // non-syntactically-named argument at the call boundary; the method
        // path lacked this, so a Pair-valued variable/array-element/return
        // value leaked its named flavour straight into method dispatch
        // (`Pair.new($k,$v)` misbinding as a named arg, etc). Mirror the
        // function path here so both call kinds erase the flavour identically.
        if !Self::is_named_arg_expr(arg) {
            self.code.emit(OpCode::ContainerizePair);
        }
    }

    /// Compile the value of the call argument `arg`.
    // Cost: O(n), n = nodes of `arg`.
    pub(super) fn compile_arg_expr(&mut self, arg: &Expr) {
        self.note_slip_argument(arg);
        // `f(do { $x })`: the callee gets the container the last statement
        // answers, as from a routine that returns one.
        let block = arg.peel_parens();
        if !(Self::is_block_argument(block) && self.compile_bind_through_block(block, false, false))
        {
            self.compile_expr(arg);
            self.keep_passed_slice(arg);
        }
    }

    /// Check if an expression produces an array value that needs decontainerization
    /// for slurpy flattening at call sites.
    // ast-walkers: allow -- a spine: follows the operand or the last statement that makes the value
    fn needs_decont(expr: &Expr) -> bool {
        match expr {
            Expr::ArrayVar(_) => true,
            // Assignment to @-variable returns an array
            Expr::AssignExpr { name, .. } => name.starts_with('@'),
            Expr::CompoundAssign { expanded, .. } => Self::needs_decont(expanded),
            // VarDecl/Assign in expression position (my @a = ...)
            Expr::DoStmt(stmt) => match stmt.as_ref() {
                Stmt::VarDecl { name, .. } | Stmt::Assign { name, .. } => name.starts_with('@'),
                _ => false,
            },
            _ => false,
        }
    }

    /// A bind-index marker needs the same aggregate decontainerization for a
    /// block that returns an array/hash as it gets for a direct aggregate
    /// variable. Ordinary call arguments deliberately do not use this rule:
    /// `f(do { @a })` passes one item, while the marker's first argument is
    /// consumed as the value to install in an element and must retain the
    /// aggregate itself (`%h<k> := do { @a }`).
    // ast-walkers: allow -- a spine: follows the operand or the last statement that makes the value
    fn bind_target_returns_aggregate(expr: &Expr) -> bool {
        match expr {
            Expr::ArrayVar(_) | Expr::HashVar(_) => true,
            Expr::Grouped(inner) => Self::bind_target_returns_aggregate(inner),
            Expr::Literal(value) => value.is_nil(),
            Expr::DoBlock { body, .. } => Self::bind_target_returns_aggregate_stmts(body),
            Expr::DoStmt(stmt) => Self::bind_target_returns_aggregate_stmt(stmt),
            Expr::Ternary {
                then_expr,
                else_expr,
                ..
            } => {
                Self::bind_target_returns_aggregate(then_expr)
                    && Self::bind_target_returns_aggregate(else_expr)
            }
            _ => false,
        }
    }

    fn bind_target_returns_aggregate_stmts(stmts: &[Stmt]) -> bool {
        crate::ast::last_value_stmt(stmts, crate::ast::TailSkip::Markers)
            .is_some_and(Self::bind_target_returns_aggregate_stmt)
    }

    // ast-walkers: allow -- a spine: follows the operand or the last statement that makes the value
    fn bind_target_returns_aggregate_stmt(stmt: &Stmt) -> bool {
        match stmt {
            Stmt::Expr(expr) => Self::bind_target_returns_aggregate(expr),
            Stmt::Block(body) | crate::ast::sequence!(body) => {
                Self::bind_target_returns_aggregate_stmts(body)
            }
            Stmt::If {
                then_branch,
                else_branch,
                ..
            } => {
                Self::bind_target_returns_aggregate_stmts(then_branch)
                    && (else_branch.is_empty()
                        || Self::bind_target_returns_aggregate_stmts(else_branch))
            }
            _ => false,
        }
    }

    /// Compile a function-call positional argument.
    /// Variable-like args are wrapped with source-name metadata so sigilless
    /// parameters (`\x`) can bind as writable aliases.
    pub(super) fn is_named_arg_expr(expr: &Expr) -> bool {
        match expr {
            Expr::Binary { op, .. } if *op == crate::token_kind::TokenKind::FatArrow => true,
            Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Pair(_)) => true,
            Expr::Unary { op, .. } if *op == crate::token_kind::TokenKind::Pipe => true,
            _ => false,
        }
    }

    pub(super) fn compile_call_arg(&mut self, arg: &Expr) {
        self.compile_call_arg_with_escape(arg, false);
    }

    /// Like `compile_call_arg` but lets the caller force the argument into an
    /// escaping position. Used for thread-spawning constructs (`start`) whose
    /// block argument genuinely outlives the call frame (it is stored in a
    /// Promise and run later on another thread), so the locals it captures and
    /// mutates must be promoted to shared `ContainerRef` cells (escape analysis).
    // ast-walkers: allow -- code generation: emits ops while it descends, it asks no question
    pub(super) fn compile_call_arg_with_escape(&mut self, arg: &Expr, escaping: bool) {
        let arg = Self::peel_assign_parens(arg);
        let arg = if self.bind_target_direct {
            arg
        } else {
            Self::peel_variable_parens(arg)
        };
        if let Some(source) = self.symbolic_container_source(arg) {
            self.compile_call_arg_with_escape(&source, escaping);
            return;
        }
        if self.compile_assigned_slice(arg) {
            return;
        }
        if self.bind_target_direct
            && let Some(source) = self.assigned_element_source(arg)
        {
            self.compile_call_arg_with_escape(&source, escaping);
            return;
        }
        // `f(OUTER::<$x>)`, `my $r := $OUTER::x`: the variable, not its value.
        if Self::is_outer_entry(arg) {
            let is_bind = std::mem::take(&mut self.bind_target_direct);
            self.outside_container_position(|c| c.compile_expr(arg));
            if self.emit_outer_entry_cell() {
                self.emit_bind_index_tag();
            } else if !is_bind {
                self.code.emit(OpCode::ContainerizePair);
            }
            return;
        }
        self.note_slip_argument(arg);
        // Read-and-clear at entry, like `bind_target_direct` below.
        let is_call_arg = std::mem::take(&mut self.call_arg_direct);
        // `f(++$p)` where `$p` is one of THIS routine's native `is rw`
        // parameters: `$p` is a native reference to the caller's location, and
        // rakudo's native `prefix:<++>` writes through it and hands the
        // reference back, so the callee's own `is rw` parameter binds the
        // caller's storage (`sub inner(int $p is rw) { --$p }` cancels the
        // increment two frames up). Compiling the increment as an ordinary
        // expression loses that: it leaves the incremented *value* on the
        // stack, and the callee rejects it as "a value without a container".
        //
        // Split it into the two things it means — perform the increment, then
        // pass the variable — so the argument takes the plain `Expr::Var`
        // path, which already binds a parameter through correctly. The gate in
        // `native_rw_param_incdec_operand` keeps every operand shape rakudo
        // rejects on the old value path, so those still error.
        if let Some(name) = self.native_rw_param_incdec_operand(arg) {
            self.compile_expr(arg);
            self.code.emit(OpCode::Pop);
            self.compile_call_arg_with_escape(&Expr::Var(name), escaping);
            return;
        }
        // `f($at-eos ?? $p !! ++$p)` — JSON::Fast's whitespace scanner. Each
        // arm of rakudo's conditional yields the native reference, so the
        // conditional as a whole IS that reference: whichever arm ran is what
        // binds. Compiling it as an ordinary expression would collapse both
        // arms to a value and lose the container, so compile the choice itself
        // into argument position — each arm through this same chokepoint, so
        // an arm spelled `++$p` still performs its increment and a bare `$p`
        // still binds the caller's storage. The arms may name different
        // parameters; only the one evaluated is bound.
        if let Expr::Ternary {
            cond,
            then_expr,
            else_expr,
        } = arg
            && self.is_native_rw_param_reference(then_expr)
            && self.is_native_rw_param_reference(else_expr)
        {
            self.compile_expr(cond);
            let jump_else = self.code.emit(OpCode::JumpIfFalse(0));
            self.compile_call_arg_with_escape(then_expr, escaping);
            let jump_end = self.code.emit(OpCode::Jump(0));
            self.code.patch_jump(jump_else);
            self.compile_call_arg_with_escape(else_expr, escaping);
            self.code.patch_jump(jump_end);
            return;
        }
        // `f($at-eos ?? $p !! $p = $p + 1)` — JSON::Fast's comment scanner.
        // The conditional binds tighter than `=`, so this is an assignment to
        // `($at-eos ?? $p !! $p)`, and an assignment yields the container it
        // wrote. When both arms are native `is rw` parameters, run the
        // assignment inside whichever arm is chosen, then pass that arm's
        // reference on (the condition is evaluated exactly once).
        if let Expr::LvalueCall { form, args } = arg
            && let Some(crate::lvalue_call::LvalueCall::AssignCallable(call)) =
                crate::lvalue_call::classify(form.name(), args)
            && let Expr::Ternary {
                cond,
                then_expr,
                else_expr,
            } = call.callable
            && let (Expr::Var(then_var), Expr::Var(else_var)) =
                (then_expr.as_ref(), else_expr.as_ref())
            && self.native_rw_params.contains(then_var)
            && self.native_rw_params.contains(else_var)
        {
            self.compile_expr(cond);
            let jump_else = self.code.emit(OpCode::JumpIfFalse(0));
            let mut jump_end = None;
            for (i, var) in [then_var, else_var].into_iter().enumerate() {
                // Assign inside the chosen arm, then pass that parameter on.
                self.compile_expr(&Expr::AssignExpr {
                    name: var.clone(),
                    expr: Box::new(args[2].clone()),
                    is_bind: false,
                });
                self.code.emit(OpCode::Pop);
                self.compile_call_arg_with_escape(&Expr::Var(var.clone()), escaping);
                if i == 0 {
                    jump_end = Some(self.code.emit(OpCode::Jump(0)));
                    self.code.patch_jump(jump_else);
                }
            }
            if let Some(j) = jump_end {
                self.code.patch_jump(j);
            }
            return;
        }
        // Any other conditional over containers: the arm it picks is the
        // argument. A bind's own conditional is compiled below.
        if !self.bind_target_direct
            && self.compile_container_choice(arg, |c, arm| {
                c.call_arg_direct = is_call_arg;
                c.compile_call_arg_with_escape(&Self::positional_arm(arm), escaping);
            })
        {
            return;
        }
        // Read-and-clear immediately: this call is the *direct* bind-target
        // compile iff the caller just set the flag for us. Clearing it up
        // front (before any nested `compile_expr`/`compile_call_arg`
        // recursion below) means a genuine call nested inside a bind RHS
        // (`my $x := f(@a[$i])`) sees `false` for its own argument compile,
        // so `f`'s `is rw` writeback machinery is untouched. See the field
        // doc on `bind_target_direct`.
        let is_bind_target = self.bind_target_direct;
        self.bind_target_direct = false;
        // One-shot: read and clear before any nested compilation, mirroring
        // `bind_target_direct` above, so a call nested inside this argument
        // does not inherit the suppression.
        let suppress_multidim_bind_ref = self.suppress_multidim_bind_ref_arg;
        self.suppress_multidim_bind_ref_arg = false;
        if is_bind_target
            && self.compile_bind_through_ternary(arg, escaping, suppress_multidim_bind_ref)
        {
            return;
        }
        if is_bind_target
            && Self::is_bind_container_block(arg)
            && self.compile_bind_through_block(arg, escaping, suppress_multidim_bind_ref)
        {
            return;
        }
        if is_bind_target
            && let Expr::Var(name) = arg
            && name.starts_with("__mutsu_bind_index_assign_src_")
        {
            // A nested indexed assignment stores its source location in a
            // raw compiler temporary. Read that location without the ordinary
            // GetGlobal decontainerization before tagging it for the outer
            // bind.
            let name_idx = self.variable_name_constant(name);
            self.code.emit(OpCode::GetCallTempRaw(name_idx));
            self.code
                .emit(OpCode::wrap_var_ref(name_idx, crate::opcode::NOT_A_LOCAL));
            return;
        }
        // A multi-dimensional subscript (`@a[0;1;2]`, `%h{"a";"b"}`) passed as a
        // raw `\target` / `is rw` argument must alias the underlying nested
        // slot, so a later `target = v` inside the callee mutates the real
        // container and is visible immediately. Emit a `MultiDimIndexBindRef`
        // that descends to the leaf and promotes it to a shared `ContainerRef`
        // cell (a missing hash leaf gets a deferred `HashEntryRef`); the callee
        // binds through it. Slice dimensions that can't collapse to one cell
        // yield a list of leaf cells, or fall back to the plain read value.
        //
        // Suppressed for the synthetic `__mutsu_list_assign_rhs` helper's
        // argument (see `suppress_multidim_bind_ref_arg`): that call is a
        // native value-only deitemizer, not a routine with a raw/`is rw`
        // parameter, so its argument must be a plain read.
        if !suppress_multidim_bind_ref
            && let Expr::MultiDimIndex {
                target,
                dimensions,
                is_positional,
            } = arg
        {
            self.compile_expr(target);
            for dim in dimensions {
                self.compile_expr(dim);
            }
            self.code.emit(OpCode::MultiDimIndexBindRef {
                ndims: dimensions.len() as u32,
                is_positional: *is_positional,
            });
            // `my \x = @a[0; 1]` binds the cell, as the one-dimensional
            // subscript below does (#23213).
            if is_bind_target {
                self.emit_bind_index_tag();
            }
            return;
        }
        // Inside a `return-rw` operand a single-dimension subscript argument is
        // part of the lvalue chain and must alias the element's container, the
        // same way the multi-dim form above always does.
        // A slice is a list, not a place: it goes over as it does elsewhere. So
        // does an element in the tail of an `EVAL`, which its callee asks for.
        if self.rw_return_operand
            && !(self.in_eval_unit && self.unit_tail_on_stack)
            && matches!(arg, Expr::Index { index, .. } if !Self::for_index_is_slice(index))
        {
            self.compile_rw_chain_index_arg(arg);
            return;
        }
        // A call argument's value is normally passed to the callee, not stored
        // in the caller frame, so a closure argument is conservatively
        // NON-escaping (the #2746 guard: `map {...}` / `lives-ok {...}` must not
        // box even when the whole call sits in an escaping position like
        // `my @r = map {...}`). `start` overrides this with `escaping = true`.
        // ADR-0021 I2/I3: a bareword-keyed fat-arrow (or colonpair, same AST
        // shape) written directly as this argument mints the named-argument
        // flavour, not the data default.
        if matches!(arg, Expr::Binary { op, .. } if *op == crate::token_kind::TokenKind::FatArrow) {
            self.mint_named_pair = true;
        }
        // An inline scalar declaration passed directly to a call must have a
        // lexical slot. Its VarRef then identifies a writable container even
        // when the initial value is the Any type object (`h(my $z)`). Keep the
        // request scoped to this argument; other expression declarations use
        // their existing env-only path.
        let call_arg_decl = Self::method_arg_decl_slot_name(arg)
            .filter(|name| !self.promoted_expr_decl_names.contains(name));
        let inserted = call_arg_decl
            .as_ref()
            .is_some_and(|name| self.call_arg_decl_slots.insert(name.clone()));
        self.with_escape(escaping, |c| {
            if is_bind_target {
                c.compile_expr(arg);
            } else {
                c.compile_arg_expr(arg);
            }
        });
        if inserted && let Some(name) = call_arg_decl.as_ref() {
            self.call_arg_decl_slots.remove(name);
        }
        self.maybe_promote_attr_arg_read(arg);
        if Self::needs_decont(arg) || (is_bind_target && Self::bind_target_returns_aggregate(arg)) {
            self.code.emit(OpCode::Decont);
        }
        if !Self::is_named_arg_expr(arg) {
            self.code.emit(OpCode::ContainerizePair);
        }
        // A sigil-less constant's binding is its term key (#9962). An
        // anonymous scalar assignment (`$ = value`) produces a writable
        // container, so it is wrapped with VarRef so `is rw` dispatch can
        // match. An inline declaration used as an argument (`$y := my $x`,
        // `f(my $z)`) parses to `DoStmt(VarDecl { .. })`: compiling it
        // declares the variable in the enclosing scope and leaves its value on
        // the stack, and the VarRef to the freshly-declared variable lets a
        // `:=` bind (or an `is rw` parameter) alias the new container rather
        // than snapshot its value.
        let source_name = match arg {
            // A declared routine is no variable: there is no container to tag.
            Expr::CodeVar(_) => arg.var_key().filter(|key| {
                !self.code_name_is_routine(key) && !self.is_readonly_scalar_param(key)
            }),
            // `f(my int $z = 2)` passes the assignment's native value, not `$z`.
            _ if !is_bind_target && self.leaves_native_value(arg) => None,
            // A bareword this frame does not know as a variable compiles to a
            // `GetBareWord` term lookup: it has no container to tag, and a tag
            // under its bare spelling would let `WrapVarRef` swap in whatever
            // a package store holds under that name -- a class body's nested
            // type `Q::Atom` in place of its `my constant Atom` (#11385).
            // Except a term of the code around an `EVAL`, found by its key.
            Expr::BareWord(name)
                if is_call_arg
                    && !self.bareword_denotes_variable(name)
                    && self.reads_eval_callers_term(name) =>
            {
                Some(crate::term_names::term_key(name))
            }
            Expr::BareWord(name) if !self.bareword_denotes_variable(name) => None,
            _ => self.lvalue_root_key(
                arg,
                crate::ast::LvaluePeel::ASSIGN
                    | crate::ast::LvaluePeel::DECL
                    | crate::ast::LvaluePeel::SIGILLESS,
            ),
        };
        if matches!(arg, Expr::Index { .. }) && is_bind_target {
            // `:=` bind to an Index expression (`my $x := @a[$i]`): the Index
            // compile already promoted the element to a first-class
            // `ContainerRef` cell on the stack (IndexAutovivifyLazyTerminal /
            // array_slot_ref). Just wrap it with VarRef so SetLocal's
            // `extract_varref_binding` sees `is_bind = true`.
            //
            // An ordinary subscript ARGUMENT gets nothing here: it compiles to
            // a plain `Index`, which the call emitter swaps for
            // `IndexArgRef` so a callee that binds the caller's container
            // receives the element's own location (ADR-0059 Slice 3, which
            // retired the copy-in/copy-out `__mutsu_index_rw_arg_*` temps).
            self.emit_bind_index_tag();
        } else if is_bind_target
            && let Expr::Var(name) = arg
            && Self::is_package_scalar_name(name)
        {
            // `my $x := $Pkg::y` aliases the package variable's own cell,
            // not a source resolved by name later (#13941).
            let name_idx = self.variable_name_constant(name);
            self.code.emit(OpCode::WrapPackageVarRef { name_idx });
        } else if is_bind_target
            && let Expr::Var(name) = arg
            && let Some((bare, true)) = crate::value::attr_twigil_base(name)
            && crate::value::attr_twigil_sigil(name).unwrap_or('$') == '$'
        {
            // `my $p := $!attr` aliases the attribute's OWN container, the one
            // `self` holds. A method frame reads `$!attr` out of a seeded local
            // slot, so tagging that slot (`WrapVarRef`) would box a cell that is
            // disconnected from the instance and that the method's exit would
            // later seat over the attribute, undoing a `:=` rebind a nested call
            // made meanwhile (#14663). Promote the instance's slot instead.
            let name_idx = self.code.add_constant(Value::str(bare.to_string()));
            self.code.emit(OpCode::AttrContainerRef(name_idx));
        } else if is_bind_target
            && let Expr::Var(name) = arg
            && Self::is_dot_twigil_scalar(name)
        {
            // `my $p := $.w` is `self.w`: a public accessor hands back the
            // attribute's container only when it is `is rw`, otherwise the
            // bind keeps a copy. The `.w` local is a by-name alias of the
            // attribute, so tagging it (`WrapVarRef`) would alias a non-rw
            // attribute too (#14689). Promote the cell only for `is rw`.
            let attr = name.strip_prefix('.').expect("dot twigil");
            let attr_idx = self.code.add_constant(Value::str(attr.to_string()));
            self.code.emit(OpCode::PublicRwAttrContainerRef(attr_idx));
            // Either the attribute's cell (`is rw`) or a plain value: tag it
            // as a bind so a copy lands in a fresh, assignable variable.
            let tmp = format!("__mutsu_bind_accessor_ref_{}", self.code.constants.len());
            let name_idx = self.code.add_constant(Value::str(tmp));
            self.code
                .emit(OpCode::wrap_var_ref(name_idx, crate::opcode::NOT_A_LOCAL));
        } else if is_call_arg && self.is_readonly_param_operand(arg)
            || !is_bind_target && self.reads_scalar_constant(arg)
        {
            // A readonly `$` parameter is a value, not a container: tagging it
            // would let an `is rw` parameter bind it and write into this frame
            // (#13782). Untagged, the binder refuses it with
            // `X::Parameter::RW`, as it refuses a literal.
        } else if let Some(name) = source_name {
            // Deliberately the non-ADR-0032-D1 emitter here, for EVERY arg
            // shape (including a genuine `Expr::Var`/`Expr::DoStmt` VarDecl
            // read). This call site fires for every plain call argument in
            // the language (not only an `is rw`/`:=`-bound one) purely to
            // tag its shape for LATER is-rw dispatch matching — unlike the
            // narrow, deliberate WrapVarRef sites (fat-arrow value, Pair.new
            // value-arg, Capture item, list-literal element, meta-identity
            // operand), it is not itself a container-capture-semantics site.
            // Registering it anyway is not just imprecise for a bareword
            // (`emit_wrap_var_ref_arg_tag`'s doc comment) — it also over-
            // boxes a genuine free-variable argument passed to an ordinary
            // (non-`is rw`) function: `t/hash-attr-map-default-element-
            // assign.t` broke because `lives-ok { $c.h{3} = Str }` compiles
            // `$c` as an rw-tagged argument to an internal hash-element-
            // assign helper, and boxing `$c`'s OWN declaration into a
            // `ContainerRef` cell (Half A) corrupted class-instance
            // attribute-hash access through it. Probes `V`/`W` (an `is rw`
            // argument / `:=` bind performed inside a closure) do not need
            // D1 to pass — they already work through the pre-existing
            // `free_var_writes` write-tracking machinery (ADR-0032 §1.4).
            self.emit_wrap_var_ref_arg_tag(&name);
        } else if is_bind_target
            && matches!(
                arg,
                Expr::MethodCall { .. } | Expr::DynamicMethodCall { .. }
            )
        {
            // `:=` bind to a method-call RHS (`my $ref := $obj.attr`): flag the
            // dispatch so a public attribute accessor returns the attribute
            // slot's `ContainerRef` cell instead of a value copy — the bound
            // variable then aliases the attribute container (writes through
            // either side are seen by both). A non-accessor method ignores the
            // flag and the bind degrades to today's bind-by-value.
            self.mark_trailing_method_call_as_accessor_ref();
        }
    }

    /// Whether `name` (an `Expr::Var` spelling) is a package-qualified scalar
    /// of a real package (`Pkg::x`, `GLOBAL::x`), not a twigil'd name or a
    /// pseudo-package lookup (`OUTER::x`, `CALLER::x`, ...).
    // Cost: O(n), n = length of `name`.
    fn is_package_scalar_name(name: &str) -> bool {
        let Some((head, rest)) = name.split_once("::") else {
            return false;
        };
        !rest.is_empty()
            && head.starts_with(|c: char| c.is_alphabetic() || c == '_')
            && (head == "GLOBAL" || !crate::parser::is_pseudo_package(head))
    }

    /// Insert a `MarkAccessorRefContext` immediately before the trailing
    /// `CallMethod`/`CallMethodMut` op (skipping the post-call `Decont` /
    /// `ContainerizePair` the arg compile may have appended), so that ONE
    /// dispatch sees the accessor-ref flag. Inserting (rather than emitting
    /// after the fact) is safe here: any jump patched to the call op's old
    /// index now lands on the marker and falls through to the same call.
    /// No-op when the compiled tail is not a method call.
    pub(super) fn mark_trailing_method_call_as_accessor_ref(&mut self) {
        self.insert_accessor_ref_marker(OpCode::MarkAccessorRefContext);
    }

    /// The same insertion, with the runtime-gated marker
    /// (`MarkLvalueInvocantRefContext`) ADR-0067's E6 producer emits before an
    /// lvalue method call's *invocant*. `method_name` is the OUTER method's
    /// name — the one whose invocant this is — when it is a compile-time
    /// literal, and `None` for the dynamic spelling. See that opcode's doc
    /// comment: the compiler cannot know whether that callee binds its invocant
    /// raw, so the marker is emitted for every `$obj.acc.m = v` and the VM
    /// declines it unless a raw-invocant callee is possible for that name.
    pub(super) fn mark_trailing_method_call_as_lvalue_invocant_ref(
        &mut self,
        method_name: Option<&str>,
    ) {
        let idx = method_name.map(|n| self.code.add_constant(Value::str(n.to_string())));
        self.insert_accessor_ref_marker(OpCode::MarkLvalueInvocantRefContext(idx));
    }

    /// ADR-0067's argument producer: ask a positional argument that is an
    /// attribute-accessor read to hand back the attribute's *container*, so an
    /// `is rw` / `is raw` / sigil-less parameter of `callee` binds the caller's
    /// location instead of a value copy.
    ///
    /// The marker is runtime-gated on the callee's declaration
    /// (`OpCode::MarkRwArgRefContext`), because the compiler cannot know it — a
    /// routine may be declared after its use site. No-op when the compiled tail
    /// is not a method call, or when the argument shape could not be an
    /// accessor read anyway (an argument-carrying call is never one).
    pub(super) fn mark_arg_as_rw_container_candidate(
        &mut self,
        callee: &str,
        positional: u32,
        arg: &Expr,
    ) {
        let arg = Self::peel_assign_parens(arg);
        // `f(k => @a.AT-POS(0))`; a positional one has its own way there.
        let names_element =
            positional == crate::opcode::RWARG_NAMED && Self::is_element_method_call(arg);
        if !names_element && !Self::may_hand_out_container(arg) {
            return;
        }
        // A `__mutsu_*` helper is not a user routine and has no registered
        // signature to gate on, so a marker naming one could only ever answer
        // "no". The two helpers whose *real* callee is a string argument reach
        // this through `relayed_rw_arg_callee`, which passes that real name.
        if callee.starts_with("__mutsu_") {
            return;
        }
        let callee_idx = self.code.add_constant(Value::str(callee.to_string()));
        self.insert_accessor_ref_marker(OpCode::MarkRwArgRefContext {
            callee_idx,
            positional,
        });
    }

    /// ADR-0067's argument producer for a callee with **no compile-time name**
    /// — a method call, or a call through a code value. Same intent as
    /// [`Self::mark_arg_as_rw_container_candidate`], different gate: there is
    /// no name to look up, so the marker records where the callee itself sits
    /// on the stack and the VM asks that callee's own signature. See
    /// [`OpCode::MarkRwArgRefContextCallee`].
    pub(super) fn mark_arg_as_rw_container_candidate_callee(
        &mut self,
        callee: crate::opcode::RwArgCallee,
        positional: Option<u32>,
        stack_offset: u32,
        arg: &Expr,
    ) {
        let arg = Self::peel_assign_parens(arg);
        if !Self::may_hand_out_container(arg) {
            return;
        }
        // The marker runs with the arguments of the call it precedes above the
        // callee (`f(@a.ASSIGN-POS(0, 6))`).
        let stack_offset = stack_offset
            + match arg.peel_parens() {
                Expr::MethodCall { args, .. } => args.len() as u32,
                _ => 0,
            };
        // No named argument has this shape, so it follows a `|slip`.
        let positional = positional.unwrap_or(crate::opcode::RWARG_POSITIONAL_UNKNOWN);
        self.insert_accessor_ref_marker(OpCode::MarkRwArgRefContextCallee(Box::new(
            crate::opcode::RwArgCalleeMark {
                positional,
                stack_offset,
                callee,
            },
        )));
    }

    /// ADR-0067's subscript-ARGUMENT producer: swap the just-compiled
    /// argument's trailing `Index` for [`OpCode::IndexArgRef`], so `$b(@a[0])`
    /// / `$obj.m(@a[0])` / `&g(@a[0])` can hand the element's own container to a
    /// callee that binds that argument to the caller's location.
    ///
    /// A *replacement* rather than an inserted marker, for the same reason
    /// [`Self::mark_trailing_index_as_invocant_ref`] is one: the location has to
    /// be produced by the subscript itself — once `Index` has run, the element's
    /// value is on the stack and nothing can reach back for its slot.
    ///
    /// No-op unless the argument really is a subscript whose compiled tail is a
    /// plain `Index`. The mutating/autovivifying subscript emitters
    /// (`IndexElemAutoviv`, `IndexAutovivifyLazy`) are left alone: they hand
    /// back a shared node or a deferred path, which is a different contract.
    pub(super) fn mark_arg_index_as_container_candidate_callee(
        &mut self,
        callee: crate::opcode::RwArgCallee,
        positional: Option<u32>,
        stack_offset: u32,
        arg: &Expr,
    ) {
        let arg = Self::peel_assign_parens(arg);
        let Some(positional) = positional else {
            return;
        };
        if !matches!(arg, Expr::Index { .. } | Expr::MultiDimIndex { .. }) {
            return;
        }
        // Skip back over the post-read ops the argument compile may have
        // appended, the same way `insert_accessor_ref_marker` does — the method
        // arg emitter puts a `ContainerizePair` after the subscript.
        let mut last = self.code.ops.len();
        while last > 0 {
            match self.code.ops[last - 1] {
                OpCode::Decont
                | OpCode::ContainerizePair
                | OpCode::FatalizeCallResult
                | OpCode::FatalizeSlice(_) => last -= 1,
                _ => break,
            }
        }
        if last == 0 {
            return;
        }
        last -= 1;
        // A multi-dimensional subscript hands out its leaf's container to any
        // callee, as it does in the argument list of a named routine.
        if let OpCode::MultiDimIndex {
            ndims,
            is_positional,
        } = self.code.ops[last]
        {
            self.code.ops[last] = OpCode::MultiDimIndexBindRef {
                ndims,
                is_positional,
            };
            return;
        }
        let OpCode::Index { is_positional } = self.code.ops[last] else {
            return;
        };
        self.defer_undefined_arg_root(arg, last);
        let line = self.code.op_lines[last];
        self.code.ops[last] = OpCode::IndexArgRef(Box::new(crate::opcode::IndexArgRefMark {
            mark: crate::opcode::RwArgCalleeMark {
                positional,
                stack_offset,
                callee,
            },
            is_positional,
        }));
        self.code.op_lines[last] = line;
    }

    /// ADR-0059 Slice 3: compile one argument of a *named* routine call
    /// (`g(@a[0])`, or a user-defined infix operator's operand), whose callee
    /// is looked up by name at run time ([`crate::opcode::RwArgCallee::Named`]).
    /// `callee` is `None` when no subscript producer applies, and the argument
    /// is then compiled exactly as [`Self::compile_call_arg_with_escape`] does.
    ///
    /// A single-level subscript compiles to a plain `Index` swapped for
    /// ADR-0067's `IndexArgRef`, which hands over the element's location when a
    /// candidate of the callee binds that positional to the caller's container.
    ///
    /// A *nested* subscript (`g(%h<a><b>)`) cannot be answered by one op: the
    /// inner `%h<a>` has already been read as a value by the time the last
    /// subscript runs, and a missing intermediate level reads as `Any`, which
    /// has no location. So the same gate is asked up front
    /// ([`OpCode::RwArgCalleeBindsContainer`]) and the argument is compiled
    /// twice: the ordinary read, and the `return-rw` operand's container-mode
    /// chain ([`Self::compile_rw_chain_index_arg`]), whose missing levels are
    /// the deferred vivification token — so binding creates nothing, and the
    /// first write through the parameter creates the whole path (roast
    /// `S02-types/autovivification.t`).
    ///
    /// Any index expression is accepted, computed ones included
    /// (`g(%h{@k[$i++]}<z>)`, #10044): whether a level turns out to be a slice,
    /// a `Junction` or a `WhateverCode` is a run-time fact, so the chain's
    /// lazy ops decline to an ordinary read for such an index themselves.
    ///
    /// `positional` is the argument's entry of [`Self::arg_positional_indices`];
    /// `None` there means either a named argument (never marked: a named
    /// parameter is not what this gate reads) or an argument after a `|slip`,
    /// whose signature index is only known at run time and is asked as
    /// [`crate::opcode::RWARG_POSITIONAL_UNKNOWN`].
    pub(super) fn compile_named_callee_arg(
        &mut self,
        callee: Option<&str>,
        positional: Option<u32>,
        arg: &Expr,
        escaping: bool,
    ) {
        let arg = Self::peel_variable_parens(arg);
        if let Some(first) = self.begin_late_hoist(arg) {
            self.compile_named_callee_arg(callee, positional, &first, escaping);
            return;
        }
        if self.compile_late_cell(arg) {
            return;
        }
        let arg = Self::peel_assign_parens(arg);
        if callee.is_none_or(|name| !name.starts_with("__mutsu_")) {
            // `item($y)` answers the variable's container, as `$y.item` does.
            let behind_item = Self::item_call_argument(arg);
            if let Some(source) = behind_item.or_else(|| self.symbolic_container_source(arg)) {
                self.compile_named_callee_arg(callee, positional, &source, escaping);
                if let (Some(callee), Some(positional)) = (callee, positional) {
                    self.mark_arg_as_rw_container_candidate(callee, positional, &source);
                }
                return;
            }
            if self.compile_container_choice(arg, |c, arm| {
                let arm = &*Self::positional_arm(arm);
                c.compile_named_callee_arg(callee, positional, arm, escaping);
                if let (Some(callee), Some(positional)) = (callee, positional) {
                    c.mark_arg_as_rw_container_candidate(callee, positional, arm);
                }
            }) {
                return;
            }
        }
        self.compile_unconditional_callee_arg(callee, positional, arg, escaping);
    }

    /// [`Self::compile_named_callee_arg`] of an argument that chooses no
    /// container at run time.
    // Cost: O(n), n = nodes of `arg`.
    fn compile_unconditional_callee_arg(
        &mut self,
        callee: Option<&str>,
        positional: Option<u32>,
        arg: &Expr,
        escaping: bool,
    ) {
        // A bare `$_` of a read-only slot-closed topic (ADR-19613) is the
        // slot's content as it stands: the source's own cell when the topic
        // aliases a container (a sigilless source bound to a variable), so the
        // callee writes through it, and the value otherwise, which an `is rw`
        // parameter refuses (#20135).
        if positional.is_some()
            && matches!(arg, Expr::Var(name) if name == "_")
            && let Some(slot) = self
                .readonly_topic_slot
                .filter(|slot| self.local_map.get("_") == Some(slot))
        {
            self.code.emit(OpCode::GetLocalRaw(slot));
            self.code.emit(OpCode::ContainerizePair);
            return;
        }
        // `f(@a[1] = v)`: bind the element's container when the callee wants
        // one, else pass the assignment's value (see `compile_gated_assigned_arg`).
        if self.is_readonly_param_operand(arg) {
            self.call_arg_direct = true;
            self.compile_call_arg_with_escape(arg, escaping);
            return;
        }
        if let Some(callee_name) = callee
            && positional.is_some()
            && !callee_name.starts_with("__mutsu_")
            && Self::is_assigned_arg(arg, false)
        {
            let name_idx = self.code.add_constant(Value::str(callee_name.to_string()));
            self.compile_gated_assigned_arg(
                arg,
                crate::opcode::RwArgCallee::Named { name_idx },
                positional,
                0,
                |s| s.compile_call_arg_with_escape(arg, escaping),
                |s, element| {
                    s.compile_named_callee_index_arg(callee, positional, element, escaping)
                },
            );
            return;
        }
        self.compile_named_callee_index_arg(callee, positional, arg, escaping);
    }

    /// [`argument_source`](super::list_item_cells::argument_source) of an
    /// argument of the routine `callee`, which may write the items of
    /// `f(@a.unique)`. A core routine only reads them.
    // Cost: O(n), n = nodes of `arg`.
    pub(super) fn routine_argument_source(&self, callee: &str, arg: &Expr) -> Option<Expr> {
        let core = callee.starts_with("__mutsu_")
            || crate::builtin_functions::is_builtin_function(callee)
                && !self.routine_name_taken(Symbol::intern(callee), callee);
        (!core)
            .then(|| self.core_list_cells(arg, super::list_item_cells::argument_source))
            .flatten()
    }

    fn compile_named_callee_index_arg(
        &mut self,
        callee: Option<&str>,
        positional: Option<u32>,
        arg: &Expr,
        escaping: bool,
    ) {
        // `f(@a.map({ $_ })[0])` hands over the Array element's container.
        let cells = callee
            .and_then(|callee| self.routine_argument_source(callee, arg))
            .or_else(|| self.core_list_cells(arg, super::list_item_cells::element_of_containers));
        let arg = cells.as_ref().unwrap_or(arg);
        let callee = callee.filter(|callee| {
            matches!(arg, Expr::Index { .. })
                && !Self::index_arg_is_whatever_slice(arg)
                && !Self::is_named_arg_expr(arg)
                // A `__mutsu_*` helper is not a user routine and has no
                // registered signature, so the gate could only answer "no".
                && !callee.starts_with("__mutsu_")
        });
        let Some(callee) = callee else {
            self.compile_call_arg_with_escape(arg, escaping);
            return;
        };
        let name_idx = self.code.add_constant(Value::str(callee.to_string()));
        let mark = crate::opcode::RwArgCalleeMark {
            positional: positional.unwrap_or(crate::opcode::RWARG_POSITIONAL_UNKNOWN),
            stack_offset: 0,
            callee: crate::opcode::RwArgCallee::Named { name_idx },
        };
        let nested = matches!(arg, Expr::Index { target, .. } if matches!(target.as_ref(), Expr::Index { .. }));
        if !nested {
            self.compile_call_arg_with_escape(arg, escaping);
            self.mark_arg_index_as_container_candidate_callee(
                mark.callee,
                Some(mark.positional),
                0,
                arg,
            );
            return;
        }
        // The ordinary read first, so it is the compile that consumes the
        // one-shot argument flags `compile_call_arg_with_escape` reads.
        self.compile_nested_element_arg(mark, arg, |c| {
            c.compile_call_arg_with_escape(arg, escaping)
        });
    }

    /// The two-way compile of a nested subscript argument: `ordinary`, or the
    /// container-mode chain when the callee of `mark` binds the argument to
    /// the caller's container.
    // Cost: O(n), n = nodes of `arg`.
    pub(super) fn compile_nested_element_arg(
        &mut self,
        mark: crate::opcode::RwArgCalleeMark,
        arg: &Expr,
        ordinary: impl FnOnce(&mut Self),
    ) {
        // The gate finds a callee on the stack below the argument's own slot.
        let placeholder = matches!(
            mark.callee,
            crate::opcode::RwArgCallee::Code
                | crate::opcode::RwArgCallee::Method { .. }
                | crate::opcode::RwArgCallee::DynamicMethod
                | crate::opcode::RwArgCallee::HyperMethod { .. }
                | crate::opcode::RwArgCallee::HyperDynamicMethod
        );
        if placeholder {
            self.code.emit(OpCode::LoadNil);
        }
        self.code
            .emit(OpCode::RwArgCalleeBindsContainer(Box::new(mark)));
        // `JumpIfTrue` only PEEKS its condition (it is `||`'s short-circuit),
        // which leaked the gate's Bool under the argument: a block whose value
        // is the call (`.map({ slip(@a[1][0]) })`) answered `False`. Negate it
        // and branch on the popping `JumpIfFalse` instead.
        self.code.emit(OpCode::Not);
        let to_container = self.code.emit(OpCode::JumpIfFalse(0));
        if placeholder {
            self.code.emit(OpCode::Pop);
        }
        ordinary(self);
        let to_end = self.code.emit(OpCode::Jump(0));
        self.code.patch_jump(to_container);
        if placeholder {
            self.code.emit(OpCode::Pop);
        }
        // An immutable `List`'s element is handed over raw, as a `return-rw`
        // operand's is: the parameter's writability then follows the element
        // (a `List` of values is not a set of containers), and the `List`
        // itself is never mutated to hold a promoted cell.
        let saved_raw_list_elem = self.raw_list_elem_terminal;
        self.raw_list_elem_terminal = true;
        self.compile_rw_chain_index_arg(arg);
        self.raw_list_elem_terminal = saved_raw_list_elem;
        self.code.patch_jump(to_end);
    }

    /// [`Self::compile_nested_element_arg`] of an argument of a call through a
    /// code value (`$f(%h<a><b>)`, `&g(@a[0][1])`); `false`, with nothing
    /// compiled, for any other argument.
    // Cost: O(n), n = nodes of `arg`.
    pub(super) fn compile_nested_code_arg(
        &mut self,
        callee: &crate::opcode::RwArgCallee,
        positional: Option<u32>,
        stack_offset: u32,
        arg: &Expr,
    ) -> bool {
        let element = Self::peel_assign_parens(arg);
        let (Some(positional), Expr::Index { target, .. }) = (positional, element) else {
            return false;
        };
        if !matches!(target.as_ref(), Expr::Index { .. })
            || Self::index_arg_is_whatever_slice(element)
        {
            return false;
        }
        let mark = crate::opcode::RwArgCalleeMark {
            positional,
            stack_offset,
            callee: callee.clone(),
        };
        self.compile_nested_element_arg(mark, element, |c| c.compile_arg_expr(element));
        true
    }

    /// The signature-positional index of each syntactic argument, or `None`
    /// where there is none to name: a named argument (`:k(v)` / `k => v`)
    /// consumes no positional slot, and a `|EXPR` slip spreads an unknown
    /// number of them, so every argument after one has no compile-time index at
    /// all. Used by ADR-0067's argument producers, which must name the callee's
    /// parameter, not the argument list's own offset.
    pub(super) fn arg_positional_indices(args: &[Expr]) -> Vec<Option<u32>> {
        let mut next = 0u32;
        let mut unknown = false;
        args.iter()
            .map(|arg| {
                if unknown || Self::is_named_arg_expr(arg) {
                    // A slip makes every later position unknowable; a plain
                    // named argument only skips itself.
                    unknown |= matches!(arg, Expr::Unary { op, .. }
                        if *op == crate::token_kind::TokenKind::Pipe);
                    return None;
                }
                let idx = next;
                next += 1;
                Some(idx)
            })
            .collect()
    }

    /// `@a.AT-POS(EXPR)`: a plain one-argument call on an `@` variable (not a
    /// scalar, which may hold a class with its own `AT-POS`), the positional
    /// subscript `@a[EXPR]` spelled as a
    /// method.
    pub(super) fn is_array_at_pos_call(arg: &Expr) -> bool {
        matches!(
            arg,
            Expr::MethodCall {
                target,
                name,
                args,
                modifier: None,
                quoted: false, ..
            } if args.len() == 1
                && !matches!(args[0], Expr::Unary { op: crate::token_kind::TokenKind::Pipe, .. })
                && matches!(**target, Expr::ArrayVar(_))
                && name.with_str(|n| n == "AT-POS")
        )
    }

    /// The `Expr::Index` spelling of an [`Self::is_array_at_pos_call`] argument;
    /// any other expression is returned unchanged.
    pub(super) fn at_pos_call_as_index(arg: &Expr) -> Expr {
        match arg {
            Expr::MethodCall { target, args, .. } if Self::is_array_at_pos_call(arg) => {
                Expr::Index {
                    target: target.clone(),
                    index: Box::new(args[0].clone()),
                    is_positional: true,
                    spelling: Default::default(),
                }
            }
            other => other.clone(),
        }
    }

    /// Whether an argument expression *could* be a public attribute accessor
    /// read (`$c.v`) or a direct private/public attribute read (`$!v`/`$.v`
    /// compiled as a bare `Expr::Var`) — the two shapes whose compiled
    /// bytecode can answer a pending rw-container marker with the attribute's
    /// shared container instead of a value copy (`try_fast_accessor_read`'s
    /// `want_ref` branch for the first shape, `exec_resolve_attr_rw_candidate_op`
    /// for the second). Keeping the test here (rather than leaving it to the
    /// runtime) is what stops the marker being emitted, and its callee lookup
    /// executed, for the overwhelming majority of call arguments.
    ///
    /// `$(...)` is one more: the item is in a container of its own.
    // Cost: O(1), nested parentheses aside.
    pub(super) fn may_hand_out_container(arg: &Expr) -> bool {
        matches!(
            arg.peel_parens(),
            Expr::Contextualizer {
                kind: crate::ast::ContextKind::Item,
                ..
            }
        ) || Self::is_accessor_shaped_arg(arg)
    }

    /// The shape half of [`Self::may_hand_out_container`]: an argument-less
    /// method call, an attribute, or a call that stores an element and answers
    /// its container (`@a.ASSIGN-POS(0, 6)`).
    // Cost: O(1), nested parentheses aside.
    pub(super) fn is_accessor_shaped_arg(arg: &Expr) -> bool {
        matches!(
            arg.peel_parens(),
            Expr::MethodCall {
                args,
                modifier: None,
                quoted: false,
                ..
            } if args.is_empty()
                || args.len() == 2 && Self::is_element_method_call(arg)
        ) || matches!(arg.peel_parens(), Expr::Var(name) | Expr::CodeVar(name)
            if crate::value::attr_twigil_base(name).is_some())
    }

    /// Whether `expr` calls one of the methods that answer the container of an
    /// element: `@a.AT-POS(0)`, `%h.ASSIGN-KEY("a", 6)`.
    // Cost: O(1), nested parentheses aside.
    pub(super) fn is_element_method_call(expr: &Expr) -> bool {
        let Expr::MethodCall {
            name,
            args,
            modifier: None,
            quoted: false,
            ..
        } = expr.peel_parens()
        else {
            return false;
        };
        match args.len() {
            1 => name.with_str(|n| matches!(n, "AT-POS" | "AT-KEY")),
            2 => name.with_str(|n| matches!(n, "ASSIGN-POS" | "ASSIGN-KEY")),
            _ => false,
        }
    }

    /// Turn the trailing `X.values` call, a by-name `CallMethodMut` that hands
    /// out the receiver's element containers (ADR-0045), into the by-value
    /// `CallMethod` that yields the element values. Only for a `for` loop
    /// whose body cannot observe the difference (`topic_alias_unobservable`):
    /// a container it never writes, binds or compares by identity is the
    /// value it holds. The marker in front keeps a Hash receiver from handing
    /// out its containers all the same, as a by-value call on an expression's
    /// Hash does (#22596). No-op when the tail is any other shape.
    // Cost: O(1).
    pub(super) fn demote_trailing_values_call_to_read(&mut self) {
        // A fatal scope's call-result check may follow the call (#18624).
        let mut at = self.code.ops.len().saturating_sub(1);
        if at > 0 && matches!(self.code.ops.get(at), Some(OpCode::FatalizeCallResult)) {
            at -= 1;
        }
        let Some(OpCode::CallMethodMut {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted,
            arg_sources_idx: None,
            ..
        }) = self.code.ops.get(at)
        else {
            return;
        };
        let is_values = self.code.constants.get(*name_idx as usize).is_some_and(
            |c| matches!(c.view(), crate::value::ValueView::Str(s) if s.as_str() == "values"),
        );
        if !is_values {
            return;
        }
        let demoted = OpCode::CallMethod {
            name_idx: *name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: *quoted,
            arg_sources_idx: None,
        };
        // A quoted name does not reach the lane that consumes the marker.
        let quoted = *quoted;
        self.code.ops[at] = demoted;
        if !quoted {
            self.insert_accessor_ref_marker(OpCode::MarkValuesReadContext);
        }
    }

    pub(super) fn insert_accessor_ref_marker(&mut self, marker: OpCode) {
        let mut i = self.code.ops.len();
        while i > 0 {
            match &self.code.ops[i - 1] {
                // `WrapVarRef` is skippable alongside `Decont`/`ContainerizePair`
                // for the `ResolveAttrRwCandidate` anchor below: every
                // `$!attr`/`$.attr` call argument gets tagged with it
                // (`emit_wrap_var_ref_arg_tag`, for rw-source tracking
                // regardless of container-candidacy), so it can sit between
                // that op and the trailing call for that shape (a plain-sub
                // call site emits it; a method-call site does not). It is
                // never present after a bare accessor-call argument (`$c.v`)
                // — `positional_arg_source_name` does not match
                // `Expr::MethodCall` — so skipping it here cannot walk past an
                // unrelated `WrapVarRef` belonging to a different argument.
                // A fatal scope's call-result check follows its call (#18624),
                // and the itemization of `$.attr` its accessor call.
                OpCode::Decont
                | OpCode::Itemize
                | OpCode::ContainerizePair
                | OpCode::WrapVarRef { .. }
                | OpCode::FatalizeCallResult => i -= 1,
                OpCode::CallMethod { .. }
                | OpCode::CallMethodMut { .. }
                | OpCode::CallMethodDynamic { .. }
                | OpCode::CallMethodDynamicMut { .. }
                | OpCode::ResolveAttrRwCandidate(..) => {
                    // Keep the ip -> line table (`op_lines`) aligned with `ops`:
                    // the marker inherits the call's line.
                    let line = self.code.op_lines[i - 1];
                    if matches!(
                        marker,
                        OpCode::MarkRwArgRefContext { .. } | OpCode::MarkRwArgRefContextCallee(..)
                    ) {
                        // An argument's container passes the itemization of `$.attr`.
                        if let Some(op @ OpCode::Itemize) = self.code.ops.get_mut(i) {
                            *op = OpCode::ItemizeArg;
                        } else if let Some(source) = self.item_call_source(i - 1) {
                            self.code.ops.insert(i, OpCode::ItemArgContainer(source));
                            self.code.op_lines.insert(i, line);
                        }
                    }
                    self.code.ops.insert(i - 1, marker);
                    self.code.op_lines.insert(i - 1, line);
                    return;
                }
                _ => return,
            }
        }
    }

    /// What `$(EXPR)` itemizes. (`EXPR.item` may be a method of the object's
    /// own.)
    // Cost: O(1).
    pub(super) fn itemized_operand(expr: &Expr) -> Option<&Expr> {
        match expr {
            Expr::Contextualizer {
                kind: crate::ast::ContextKind::Item,
                inner,
            } => Some(inner),
            _ => None,
        }
    }

    /// The operand of an itemization when it may answer a container, which the
    /// itemization then hands on: `$(@a[0])`, `$($o.v)`, `$(f())`.
    // Cost: O(p), p = parentheses around the operand.
    pub(super) fn itemized_container_source(expr: &Expr) -> Option<&Expr> {
        let operand = Self::itemized_operand(expr)?.peel_parens();
        matches!(
            operand,
            Expr::Var(_)
                | Expr::Index { .. }
                | Expr::MethodCall { .. }
                | Expr::Call { .. }
                | Expr::CallOn { .. }
        )
        .then_some(operand)
    }

    /// After `expr` was compiled for a binding: when it ends in an `.item` call
    /// (`$(5)`, `$x.item`), leave the item's container.
    // Cost: O(1).
    pub(super) fn emit_item_container(&mut self) {
        let mut at = self.code.ops.len();
        while at > 0 && matches!(self.code.ops[at - 1], OpCode::ContainerizePair) {
            at -= 1;
        }
        if at > 0
            && let Some(source) = self.item_call_source(at - 1)
        {
            self.code.emit(OpCode::ItemContainer(source));
        }
    }

    /// For the `.item` call at op `at` (`$(5)`, `$x.item`): the name of the
    /// variable it is called on, or `Some(None)` for a value. `None` for any
    /// other call, and for an element (`@a[0].item`), whose container the
    /// receiver's subscript did not keep.
    // Cost: O(1).
    fn item_call_source(&self, at: usize) -> Option<Option<(u32, u32)>> {
        let (name_idx, source) = match &self.code.ops[at] {
            OpCode::CallMethod {
                name_idx,
                arity: 0,
                modifier_idx: None,
                quoted: false,
                ..
            } => (*name_idx, None),
            OpCode::CallMethodMut {
                name_idx,
                arity: 0,
                modifier_idx: None,
                quoted: false,
                target_name_idx,
                target_slot,
                ..
            } => (
                *name_idx,
                Some((*target_name_idx, target_slot.unwrap_or(u32::MAX))),
            ),
            _ => return None,
        };
        let is_item = self
            .code
            .constants
            .get(name_idx as usize)
            .is_some_and(|name| name.as_str() == Some("item"));
        let of_element = at.checked_sub(1).is_some_and(|before| {
            matches!(
                self.code.ops[before],
                OpCode::Index { .. }
                    | OpCode::IndexInvocantRef { .. }
                    | OpCode::MultiDimIndex { .. }
            )
        });
        (is_item && !of_element).then_some(source)
    }

    /// Read the root of the subscript argument `arg` (`f($x<a>)`,
    /// `f(x{@p[0]})`), whose `Index` is op `last`, as its container while it
    /// holds nothing yet: a parameter that binds the element then creates it
    /// in `$x` on the first write.
    // Cost: O(1).
    fn defer_undefined_arg_root(&mut self, arg: &Expr, last: usize) {
        let Expr::Index { target, .. } = arg else {
            return;
        };
        let Some((_, read_at)) = self
            .subscript_read
            .filter(|(index_at, _)| *index_at == last)
        else {
            return;
        };
        let captured = match target.as_ref() {
            Expr::Var(name) if Self::is_plain_lexical_name(name) => Some(name),
            Expr::BareWord(name) if self.sigilless_locals.contains(name.as_str()) => None,
            _ => return,
        };
        match (&self.code.ops[read_at], captured) {
            (OpCode::GetLocal(slot), _) => {
                self.code.ops[read_at] = OpCode::GetLocalDeferred(*slot);
            }
            (OpCode::GetGlobal(..), Some(name)) => {
                self.register_deferred_root_if_free(name);
                self.defer_read_by_name(read_at);
            }
            _ => {}
        }
    }

    /// Compile the root variable of an element topic (`given $x<a>`): a plain
    /// scalar still holding `Any` is read as its container, which a write
    /// through `$_` vivifies.
    pub(super) fn compile_element_topic_root(&mut self, root: &Expr) {
        if !matches!(root, Expr::Var(_)) || !self.emit_bind_chain_raw_target(root) {
            self.compile_expr(root);
        }
    }

    /// Compile what a writing loop slices (`for $s[0, 1]`, `for %h<x>[0, 1]`): a
    /// scalar still holding `Any`, or an element that does not exist, is read as
    /// its location, so that the loop's writes create the containers on the way.
    // Cost: O(n), n = nodes of `root`.
    pub(super) fn compile_slice_loop_root(&mut self, root: &Expr) {
        match root.peel_parens() {
            inner @ Expr::Index { .. } => {
                let saved_av = std::mem::replace(&mut self.scalar_bind_autovivify, true);
                let saved_terminal = std::mem::replace(&mut self.bind_terminal, false);
                let saved_raw = std::mem::replace(&mut self.raw_list_elem_terminal, false);
                self.compile_expr(inner);
                self.scalar_bind_autovivify = saved_av;
                self.bind_terminal = saved_terminal;
                self.raw_list_elem_terminal = saved_raw;
            }
            _ => {
                self.compile_element_topic_root(root);
                self.emit_attribute_container_target(root);
            }
        }
    }

    /// Compile the slice `target` (`$s<a b>`, `%h{*}`) as the list of its
    /// elements' containers, missing elements included. Emits nothing and
    /// answers `false` for any other expression, and for a positional slice of
    /// an array variable, whose receiver opcode hands out the cells itself.
    // Cost: O(n), n = nodes of `target`.
    pub(super) fn emit_slice_locations(&mut self, target: &Expr) -> bool {
        let Expr::Index {
            target: root,
            index,
            is_positional,
            ..
        } = target.peel_parens()
        else {
            return false;
        };
        let holds_elements = match root.as_ref() {
            Expr::Var(name) => Self::is_plain_lexical_name(name),
            Expr::HashVar(_) => !*is_positional,
            Expr::Index { .. } => true,
            Expr::MethodCall { .. } => !*is_positional && Self::is_accessor_shaped_arg(root),
            _ => false,
        };
        let is_slice = match index.as_ref() {
            Expr::ArrayVar(_) => true,
            other => Self::for_index_is_slice(other),
        };
        if !holds_elements || !is_slice {
            return false;
        }
        self.compile_slice_loop_root(root);
        self.compile_subscript_index(index);
        self.code.emit(OpCode::IndexAutovivifyLazyTerminal {
            is_positional: *is_positional,
            raw_list_elem: true,
        });
        true
    }

    /// ADR-0067's subscript-receiver producer: swap the just-compiled receiver's
    /// trailing `Index` for [`OpCode::IndexInvocantRef`], so `@a[0].mut` /
    /// `%h<a>.mut` can hand the element's own container to a callee that binds
    /// its invocant raw. A `|@a[0,]` operand also uses its `slice_cells` mode
    /// to keep element containers through `MakeSlip` for an rw argument.
    ///
    /// A *replacement* rather than an inserted marker, because the location has
    /// to be produced by the subscript itself: unlike the E6 accessor producer,
    /// there is no later op that could still reach back for it — `Index` has
    /// already read the element's value out of the container.
    ///
    /// No-op unless the receiver really is a subscript whose compiled tail is a
    /// plain `Index`. The mutating subscript-method path (`@a[0].push`) compiles
    /// to `IndexElemAutoviv` instead and is left alone: it hands back the
    /// element's shared node for in-place mutation, which is a different
    /// contract from replacing the element.
    pub(super) fn mark_trailing_index_as_invocant_ref(
        &mut self,
        target: &Expr,
        vivify: bool,
        slice_cells: bool,
        cell: bool,
    ) {
        if !matches!(target, Expr::Index { .. }) {
            return;
        }
        if let Some(at) = self.last_value_op()
            && let last = &mut self.code.ops[at]
            && let OpCode::Index { is_positional } = *last
        {
            *last = OpCode::IndexInvocantRef {
                is_positional,
                vivify,
                slice_cells,
                cell,
            };
        }
    }

    /// Whether `method` hands its receiver's elements to the caller or to a
    /// callback, so a slice receiver must be the `List` of the elements' own
    /// cells for a write through `$_` (or a `kv` value) to reach the source
    /// (see `OpCode::IndexInvocantRef::slice_cells`).
    // Cost: O(1).
    pub(super) fn method_iterates_receiver_elements(method: &str) -> bool {
        matches!(
            method,
            "map"
                | "grep"
                | "first"
                | "deepmap"
                | "duckmap"
                | "reduce"
                | "produce"
                | "nodemap"
                | "kv"
                | "pairs"
                | "values"
        )
    }

    /// True when `arg` is a whole-container selection the argument producer
    /// does not hand out as element locations (`%h{*}`, `@a[**]`), so the
    /// named-call emitter leaves it a plain `Index`. A literal index list, a
    /// range or `@a[*]` does reach the producer, which hands a callee that
    /// binds its argument's location the selected elements' locations (#13786)
    /// and declines every other shape at run time.
    // Cost: O(1).
    pub(super) fn index_arg_is_whatever_slice(arg: &Expr) -> bool {
        let Expr::Index {
            index,
            is_positional,
            ..
        } = arg
        else {
            return false;
        };
        match index.as_ref() {
            Expr::Whatever => !*is_positional,
            Expr::HyperWhatever => true,
            _ => false,
        }
    }

    /// The `X::Redeclaration` of a placeholder after its plain name is
    /// declared, or the `X::Undeclared` of a scalar `$name` that `body` uses before its
    /// placeholder `$^name` (one of `params`), or whose placeholder only a
    /// block inside `body` has (`{ for 1 { $^b }; say $b }`).
    ///
    /// The parser and the scan for undeclared variables refuse all of them
    /// ahead of the run; this is for a unit they do not judge.
    // Cost: O(p * n), p = placeholders in `body`, n = size of `body`.
    pub(super) fn check_placeholder_conflicts(
        &self,
        params: &[String],
        body: &[Stmt],
    ) -> Option<Value> {
        use crate::ast::has_var_decl;
        use crate::placeholder_order::{
            bare_name_shadowed_by_nested_placeholder, bare_precedes_placeholder,
        };
        let redeclared = params
            .iter()
            .find_map(|param| Self::placeholder_redeclaration(param, body));
        if redeclared.is_some() {
            return redeclared;
        }
        let undeclared = |name: &str| {
            !self.local_map.contains_key(name)
                && !has_var_decl(body, name)
                && !params.iter().any(|param| param == name)
        };
        let name = params
            .iter()
            .filter_map(|param| param.strip_prefix('^'))
            .find(|name| undeclared(name) && bare_precedes_placeholder(body, name))
            .map(str::to_string)
            .or_else(|| {
                bare_name_shadowed_by_nested_placeholder(body, params)
                    .filter(|name| undeclared(name))
            })?;
        let symbol = Value::str(format!("${name}"));
        let mut attrs = std::collections::HashMap::new();
        attrs.insert(
            "message".to_string(),
            Value::str(crate::value::exception_message::undeclared_message(
                "Variable",
                &format!("${name}"),
                &[],
            )),
        );
        for attr in ["name", "symbol", "post"] {
            attrs.insert(attr.to_string(), symbol.clone());
        }
        attrs.insert("highexpect".to_string(), Value::array(vec![]));
        attrs.insert("suggestions".to_string(), Value::array(vec![]));
        Some(Value::make_instance(Symbol::intern("X::Undeclared"), attrs))
    }

    /// Whether `arg` declares a native scalar and initializes it.
    // Cost: O(1).
    pub(super) fn is_initialized_native_decl(&self, arg: &Expr) -> bool {
        let Expr::DoStmt(stmt) = arg.peel_spelled() else {
            return false;
        };
        matches!(
            stmt.as_ref(),
            Stmt::VarDecl {
                name,
                type_constraint: Some(tc),
                has_initializer: true,
                ..
            } if !name.starts_with(['@', '%', '&']) && self.is_native_type_constraint(tc)
        )
    }

    /// Whether `arg` stores into a native scalar as it is evaluated
    /// (`my int $x = 1`, `$x = 1`, `$x += 1`): the expression's result is the
    /// stored value, with no container an `is rw` parameter could bind. A
    /// native `is rw` parameter is the exception: it holds a reference, which
    /// its assignment leaves (JSON::Fast's `parse-array($text, $pos = $pos + 1)`).
    // Cost: O(1).
    pub(super) fn leaves_native_value(&self, arg: &Expr) -> bool {
        let target = match Self::peel_assign_parens(arg) {
            Expr::AssignExpr {
                name,
                is_bind: false,
                ..
            } => Some(name.as_str()),
            Expr::CompoundAssign { target, .. } => match target.as_ref() {
                Expr::Var(name) => Some(name.as_str()),
                _ => None,
            },
            _ => return self.is_initialized_native_decl(arg),
        };
        target.is_some_and(|name| {
            !name.starts_with(['@', '%', '&'])
                && !self.native_rw_params.contains(name)
                && self
                    .local_types
                    .get(name)
                    .is_some_and(|tc| self.is_native_type_constraint(tc))
        })
    }

    /// Whether a parameter's declared type is one of Raku's *native* types —
    /// the ones whose storage is a machine value rather than a `Scalar`, so an
    /// `is rw` parameter of that type binds a native reference.
    pub fn is_native_type_constraint(&self, constraint: &str) -> bool {
        let constraint = self.resolve_type_alias_constraint(constraint);
        let constraint = constraint
            .strip_suffix(":D")
            .or_else(|| constraint.strip_suffix(":U"))
            .or_else(|| constraint.strip_suffix(":_"))
            .unwrap_or(&constraint);
        crate::native_types::is_native_int_type(constraint)
            || matches!(constraint, "num" | "num32" | "num64" | "str")
    }

    /// Record this routine's native-typed `is rw` parameters, which
    /// [`Compiler::native_rw_param_incdec_operand`] gates on. See the field
    /// doc on `native_rw_params`.
    /// Record each native-integer parameter's declared type in `local_types`,
    /// as a `my int $x` declaration records its own, so the arithmetic on it
    /// takes the same native (wrapping) operation a native variable gets:
    /// `sub f(int $a) { $a + 1 }` wraps at the int64 edge in rakudo and in
    /// TRIR, and the untyped path must agree with both (#9270). Only native
    /// integer types are seeded; a boxed parameter type would feed the
    /// compile-time literal checks that read the same map.
    pub fn seed_native_int_param_types(&mut self, param_defs: &[crate::ast::ParamDef]) {
        for pd in param_defs {
            if pd.name.is_empty() || pd.slurpy || pd.double_slurpy {
                continue;
            }
            self.boxed_native_scalars.remove(&pd.name);
            if let Some(tc) = pd.type_constraint.as_deref()
                && self.is_native_type_constraint(tc)
            {
                // A parameter shadows any outer name it reuses: it is a
                // read-only native value exactly when no trait binds it to a
                // container (see `native_ro_params`).
                if pd
                    .traits
                    .iter()
                    .any(|t| matches!(t.as_str(), "rw" | "copy" | "raw"))
                {
                    self.native_ro_params.remove(&pd.name);
                } else {
                    self.native_ro_params.insert(pd.name.clone());
                }
                self.local_types
                    .insert(pd.name.clone(), self.resolve_type_alias_constraint(tc));
            }
        }
    }

    pub fn seed_native_rw_params(&mut self, param_defs: &[crate::ast::ParamDef]) {
        self.native_rw_params = param_defs
            .iter()
            .filter(|pd| {
                !pd.name.is_empty()
                    && pd
                        .type_constraint
                        .as_deref()
                        .is_some_and(|tc| self.is_native_type_constraint(tc))
                    && pd.traits.iter().any(|t| t == "rw")
            })
            .map(|pd| pd.name.clone())
            .collect();
    }

    /// A call argument that still denotes one of the enclosing routine's
    /// native `is rw` parameters after being evaluated — `++$p` / `--$p`, or a
    /// conditional whose arms both do — which is what rakudo lets bind through
    /// to another native `is rw` parameter. Returns the parameter's name.
    ///
    /// Deliberately NOT matched: the postfix forms (`$p++` yields the old
    /// value, and rakudo rejects it here with "Expected a modifiable native
    /// int argument"), and any operand that is not such a parameter (a plain
    /// `my int $x`, or a non-native `$p is rw`, both of which rakudo also
    /// rejects). Keeping those on the existing value path preserves the error.
    pub(super) fn native_rw_param_incdec_operand(&self, arg: &Expr) -> Option<String> {
        let Expr::Unary { op, expr, .. } = arg else {
            return None;
        };
        if !matches!(
            op,
            crate::token_kind::TokenKind::PlusPlus | crate::token_kind::TokenKind::MinusMinus
        ) {
            return None;
        }
        let Expr::Var(name) = expr.as_ref() else {
            return None;
        };
        self.native_rw_params.contains(name).then(|| name.clone())
    }

    /// Does this argument sub-expression still denote a native `is rw`
    /// parameter after it is evaluated? True for the bare parameter and for a
    /// prefix increment/decrement of one — the two shapes rakudo keeps as a
    /// reference. Used to decide whether a conditional argument
    /// ([`Compiler::compile_call_arg_with_escape`]) can bind through.
    pub(super) fn is_native_rw_param_reference(&self, expr: &Expr) -> bool {
        match expr {
            Expr::Var(name) => self.native_rw_params.contains(name),
            _ => self.native_rw_param_incdec_operand(expr).is_some(),
        }
    }

    /// Check for assignment to native-typed read-only parameters inside a
    /// sub/method/block body. Returns an X::Assignment::RO::Comp error value
    /// if such an assignment is found.
    pub fn check_native_readonly_param_assignment(
        param_defs: &[crate::ast::ParamDef],
        body: &[Stmt],
    ) -> Option<Value> {
        // Build set of native-typed param names that are NOT `is rw` or `is copy`
        let readonly_native_params: std::collections::HashSet<&str> = param_defs
            .iter()
            .filter(|pd| {
                let is_native = pd.type_constraint.as_deref().is_some_and(|tc| {
                    crate::native_types::is_native_int_type(tc)
                        || matches!(tc, "num" | "num32" | "num64" | "str")
                });
                let has_rw_or_copy = pd
                    .traits
                    .iter()
                    .any(|t| t == "rw" || t == "copy" || t == "raw");
                // An attribute-binding parameter (`uint32 :$!mode`) binds the
                // attribute itself, which stays assignable (#21784).
                let binds_attribute = pd.name.starts_with(['!', '.']);
                is_native && !has_rw_or_copy && !binds_attribute
            })
            .map(|pd| pd.name.as_str())
            .collect();
        if readonly_native_params.is_empty() {
            return None;
        }
        fn scan_stmts(
            stmts: &[Stmt],
            readonly: &std::collections::HashSet<&str>,
        ) -> Option<String> {
            for stmt in stmts {
                if let Some(name) = scan_stmt(stmt, readonly) {
                    return Some(name);
                }
            }
            None
        }
        fn scan_stmt(stmt: &Stmt, readonly: &std::collections::HashSet<&str>) -> Option<String> {
            match stmt {
                Stmt::Assign { name, .. } => {
                    if readonly.contains(name.as_str()) {
                        return Some(format!("${}", name));
                    }
                }
                Stmt::If {
                    then_branch,
                    else_branch,
                    ..
                } => {
                    if let Some(n) = scan_stmts(then_branch, readonly) {
                        return Some(n);
                    }
                    if let Some(n) = scan_stmts(else_branch, readonly) {
                        return Some(n);
                    }
                }
                Stmt::For { body, .. }
                | Stmt::While { body, .. }
                | Stmt::Loop { body, .. }
                | Stmt::Block(body)
                | crate::ast::sequence!(body)
                | Stmt::Default(body)
                | Stmt::Catch(body)
                | Stmt::Control(body) => {
                    if let Some(n) = scan_stmts(body, readonly) {
                        return Some(n);
                    }
                }
                Stmt::Given { body, .. } | Stmt::When { body, .. } => {
                    if let Some(n) = scan_stmts(body, readonly) {
                        return Some(n);
                    }
                }
                _ => {}
            }
            None
        }
        if let Some(var_name) = scan_stmts(body, &readonly_native_params) {
            let msg = format!("Cannot assign to readonly variable {}", var_name);
            let mut attrs = std::collections::HashMap::new();
            attrs.insert("variable".to_string(), Value::str(var_name));
            attrs.insert("message".to_string(), Value::str(msg));
            return Some(Value::make_instance(
                crate::symbol::Symbol::intern("X::Assignment::RO::Comp"),
                attrs,
            ));
        }
        None
    }
}
