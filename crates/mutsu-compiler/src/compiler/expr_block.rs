use super::*;

/// The regex a `token`/`rule`/`regex` declaration with the body `body`
/// declares.
// Cost: O(1).
fn declared_regex(body: &[Stmt]) -> Option<&crate::ast::regex_lit::RegexLit> {
    match body {
        [Stmt::Expr(Expr::Literal(literal))] => literal.as_regex(),
        _ => None,
    }
}

impl Compiler {
    /// The type a variable declared with a `::NAME` type (`tc`) gets.
    ///
    /// `::?CLASS` is the enclosing class, with its `:U`/`:D`/`:_` smiley. Any
    /// other `::T` (`my ::a $a`) names no existing type. Outside a signature
    /// nothing binds the capture, and rakudo types the variable `NQPMu` (no Mu
    /// methods, so `say $x` dies with X::Method::NotFound, and any assignment
    /// fails the type check).
    // TODO: bind the capture name (`a`) as a type alias for the
    // declared/inferred type so `::a` is usable as a type later.
    // TODO: a method body does not know its class here (and a role body's
    // consuming class is dynamic), so the class check is dropped to `Mu` + the
    // smiley; the correct approach resolves `::?CLASS` at run time.
    // Cost: O(n), n = the length of `tc`.
    pub(super) fn captured_decl_type(&self, tc: &str) -> String {
        let class = self.static_class.as_deref().unwrap_or("Mu");
        // `my Int(::?CLASS) $x` coerces from the class.
        if !tc.starts_with("::") {
            return tc.replace("(::?CLASS", &format!("({class}"));
        }
        match tc.strip_prefix("::?CLASS") {
            Some(smiley) if smiley.is_empty() || smiley.starts_with(':') => {
                format!("{class}{smiley}")
            }
            _ => "NQPMu".to_string(),
        }
    }

    /// Whether a `with` condition is a value expression rather than a
    /// location: anything but a variable, an element, a declaration or an
    /// assignment. Its topic is read-only, as rakudo binds the value (#20087).
    /// A call may still return a container (`is rw`), which the `Given` op
    /// aliases at run time. A short-circuit operator (`//`, `||`, `&&`, `^^`,
    /// `and`, `or`, `?? !!`) returns the operand it chose, container and all,
    /// so it is a value only when every operand is one (zef's
    /// `with $!ver // $!version { ... $_ = ... }`).
    // Cost: O(n), n = nodes of the condition's operator spine.
    fn with_condition_is_value(expr: &Expr) -> bool {
        // The operands still to judge; every one must be a value.
        let mut pending = vec![expr];
        while let Some(mut expr) = pending.pop() {
            while let Expr::Grouped(inner) = expr {
                expr = inner;
            }
            match expr {
                Expr::Binary {
                    left,
                    op:
                        TokenKind::SlashSlash
                        | TokenKind::OrOr
                        | TokenKind::AndAnd
                        | TokenKind::XorXor
                        | TokenKind::OrWord
                        | TokenKind::AndWord,
                    right,
                    ..
                } => {
                    pending.push(left);
                    pending.push(right);
                }
                Expr::Ternary {
                    then_expr,
                    else_expr,
                    ..
                } => {
                    pending.push(then_expr);
                    pending.push(else_expr);
                }
                Expr::Var(_)
                | Expr::ArrayVar(_)
                | Expr::HashVar(_)
                | Expr::DoStmt(_)
                | Expr::AssignExpr { .. }
                | Expr::CompoundAssign { .. } => return false,
                // A slice answers a List.
                Expr::Index { index, .. } if !Self::for_index_is_slice(index) => return false,
                _ => {}
            }
        }
        true
    }

    /// Whether an expression-position scalar declaration (`(my int $j =
    /// $i)` inside an `nqp::stmts`, `(my $x = f())` as an argument) takes a
    /// local slot like the statement form, instead of living in `env` only.
    /// The slot is what every later read and store of the name in this
    /// frame resolves to (`GetLocal`/`AssignExprLocal`), where the env-only
    /// form paid a by-name lookup per access -- in a loop body, per
    /// iteration. Left env-only: `state` (its own slot route), anonymous
    /// scalars, container sigils (their own rules above), a declaration with
    /// a trait (`is default(...)` is applied by the env-only store path),
    /// and compiler temporaries (`__with_tmp_*`), whose stores keep the
    /// value un-itemized.
    fn expr_scalar_decl_takes_slot(
        name: &str,
        is_state: bool,
        anonymous_scalar: bool,
        no_traits: bool,
    ) -> bool {
        !is_state
            && !anonymous_scalar
            && no_traits
            && !name.starts_with(['@', '%', '&', '_', '!', '.', '*', '?'])
            && !crate::qualified::is_qualified_str(name)
    }

    /// Compile `stmt` for its value.
    // ast-walkers: allow -- code generation; it compiles the same `given` again
    // once the block's own `@_` is set up.
    // Cost: O(n), n = size of `stmt`.
    pub(super) fn compile_expr_do_stmt(&mut self, stmt: &Stmt) {
        if let Some(again) = self.redeclared_variable(stmt) {
            self.compile_redeclaration_term(again);
            return;
        }
        if let Some(own) = self.native_redeclaration(stmt) {
            self.compile_expr_do_stmt(&own);
            return;
        }
        if let Some(bind) = Self::constant_as_variable_bind(stmt) {
            self.compile_constant_bind(stmt, &bind, true);
            return;
        }
        if let Some((bare, block)) = crate::ast::will_complain::split(stmt) {
            self.compile_complaining_decl_value(&bare, &block);
            return;
        }
        let rewritten = Self::is_feed_modifier(stmt)
            .then(|| self.hoist_feed_sinks(stmt))
            .flatten();
        let stmt = rewritten.as_ref().unwrap_or(stmt);
        let stmt = self.strip_tail_labels(stmt);
        // `(for ... -> |c { })`: the capture is declared in the body (#22777).
        let desugared = crate::rakuast::for_capture::desugar(stmt);
        let stmt = desugared.as_ref().unwrap_or(stmt);
        // A `FIRST` term outside a loop body (a loop's own are taken out by
        // `expand_loop_phasers`): its block runs once per clone of the code
        // that holds it and the term reads that value afterwards, which is
        // exactly a `state` variable's initializer (#22971).
        let first_term = match stmt {
            Stmt::Phaser {
                kind: crate::ast::PhaserKind::First,
                body,
                ..
            } => {
                let name = format!("__mutsu_first_term_{}", self.tmp_counter);
                self.tmp_counter += 1;
                Some(Self::first_term_state_decl(name, body))
            }
            _ => None,
        };
        let stmt = first_term.as_ref().unwrap_or(stmt);
        match stmt {
            Stmt::MethodDecl {
                is_my: false,
                is_our: false,
                ..
            } => {
                self.compile_named_method_value(stmt);
            }
            // `proto method NAME(...) {*}` as a term (`my constant
            // &proto-handler = proto method handler(|) {*}`,
            // Object::Trampoline). The parser hoisted a copy into the package
            // body (`rakuast::nested_methods`), which installed it as the
            // dispatcher of the package's `NAME` candidates; the term's value
            // is that proto, read back as `::?CLASS.^lookup('NAME')` (which,
            // unlike `.^find_method`, a user `method ^find_method` does not
            // override).
            Stmt::ProtoDecl {
                name,
                is_method: true,
                ..
            } => {
                self.compile_stmt(stmt);
                let lookup = Expr::MethodCall {
                    target: Box::new(Expr::Var("?CLASS".to_string())),
                    name: crate::symbol::Symbol::intern("lookup"),
                    args: vec![Expr::Literal(crate::ast::Literal::str(name.resolve()))],
                    modifier: Some('^'),
                    quoted: false,
                    sugar: false,
                };
                self.compile_expr(&lookup);
            }
            // `(temp OUTER::<$x>) + 1`: the save belongs to the scope the
            // expression is in, and so does the name of the operand.
            Stmt::SyntheticBlock(body)
                if crate::ast::temporize::binds_operand(body)
                    && let Some((last, first)) = body.split_last() =>
            {
                for stmt in first {
                    self.compile_stmt(stmt);
                }
                self.compile_tail_stmt_value(last);
            }
            // A sigil-less constant in expression position (`f((constant
            // FOO = EXPR))`, a block-final `constant FOO = EXPR`) is stored in
            // the term namespace (#9962), which only the statement-position
            // declaration knows how to set up. Declare it there and yield the
            // value back from its term slot.
            Stmt::VarDecl { name, constant, .. }
                if crate::term_names::is_term_constant_decl(name, *constant) =>
            {
                self.compile_stmt(stmt);
                let key = crate::term_names::term_key(name);
                match self.local_map.get(key.as_str()).copied() {
                    Some(slot) => {
                        self.code.emit(OpCode::GetLocal(slot));
                    }
                    None => {
                        let name_idx = self.code.add_constant(Value::str(key));
                        self.emit_read_by_name(name_idx);
                    }
                }
            }
            // A `constant @L = 1, 2` binds the List itself, which is the value
            // here as well.
            Stmt::VarDecl {
                name,
                constant: Some(_),
                ..
            } if name.starts_with(['@', '%']) => {
                self.compile_stmt_then_read(stmt, name);
            }
            Stmt::If {
                cond,
                then_branch,
                else_branch,
                binding_var,
                is_statement_modifier,
                ..
            } if Self::do_if_branch_supported(then_branch)
                && Self::do_if_branch_supported(else_branch) =>
            {
                self.compile_do_if_expr_bound(
                    cond,
                    then_branch,
                    else_branch,
                    binding_var,
                    *is_statement_modifier,
                );
            }
            Stmt::Given {
                topic,
                body,
                is_statement_modifier,
                ..
            } => {
                if self.given_with_own_args(topic, body, *is_statement_modifier, |c, given| {
                    c.compile_expr_do_stmt(given)
                }) {
                    return;
                }
                // A pointy block with no statement answers Nil.
                if body.last().is_some_and(Self::declares_pointy_param) {
                    let mut answering = stmt.clone();
                    if let Stmt::Given { body, .. } = &mut answering {
                        body.push(Stmt::Expr(Expr::Literal(crate::ast::Literal::NIL)));
                    }
                    self.compile_expr_do_stmt(&answering);
                    return;
                }
                if !*is_statement_modifier
                    && !self.rw_tail_branch
                    && let Some(given) = super::given_topic_slot::plain_pointy_topic_in_slot(topic, body)
                {
                    self.with_element_tag_pending = false;
                    self.compile_expr_do_stmt(&given);
                    return;
                }
                let topic = Self::topic_variable(topic);
                // The value form of `with %h<a> { ... }`: the condition tagged
                // the element the topic writes back to.
                let element_tagged = std::mem::take(&mut self.with_element_tag_pending);
                // An lvalue container *element* topic (`do given @a[i]`, which
                // `.=Int with @a[i]` desugars to — see modifier.rs) aliases
                // that element rw, same as the statement-position Given arm
                // (stmt.rs). Without this, the topic was pushed as a plain
                // value and `.=Int`'s mutation of `$_` never reached `@a[i]`.
                let writes = topic_container::writes_given_topic(topic, body);
                let topic = writes
                    .then(|| Self::container_behind_item(topic))
                    .flatten()
                    .unwrap_or(topic);
                let (pointy_rw, pointy_must_hold) = self.writable_pointy_param(topic, body);
                let topic = Self::with_temp_topic(topic, pointy_rw);
                let element_source = match topic {
                    Expr::Index {
                        target,
                        index,
                        is_positional,
                        ..
                    } => Self::container_var_name(target)
                        .filter(|c| {
                            let after_sigil = c.strip_prefix(['$', '@', '%']).unwrap_or(c);
                            !after_sigil.starts_with(['!', '.'])
                        })
                        .map(|c| (c, index, *is_positional)),
                    _ => None,
                };
                // An element of anything but a variable (`@!l[0]`, `$o.l[0]`,
                // `f()[0]`, `@a[0][1]`) is reached through its own container.
                let element_ref_topic = self.is_element_loop_source(topic)
                    && (pointy_rw
                        || (element_source.is_none() || topic_container::is_nested_element(topic))
                            && !topic_container::attribute_topic_unobservable(body));
                let element_source = element_source.filter(|_| !element_ref_topic);
                let has_element_source = element_source.is_some();
                let mut tagged_source = false;
                let mut choice_topic = false;
                if let Some((container, index, is_positional)) = element_source {
                    if let Expr::Index { target, .. } = topic {
                        self.compile_element_topic_root(target);
                    }
                    self.compile_expr(index);
                    let container_idx = self.variable_name_constant(&container);
                    self.code.emit(OpCode::TagElementSource {
                        container_idx,
                        positional: is_positional,
                        observed: !topic_container::attribute_topic_unobservable(body),
                    });
                    self.fatalize_element_topic(topic);
                } else if let Some(source) = self
                    .symbolic_container_source(topic)
                    .or_else(|| self.assigned_element_source(topic))
                {
                    self.compile_choice_operand(&source, false);
                    tagged_source = true;
                    choice_topic = true;
                } else if Self::is_choice_topic(topic) {
                    self.compile_choice_topic(topic);
                    tagged_source = true;
                    choice_topic = true;
                } else if element_ref_topic {
                    self.compile_element_reference(topic);
                } else if writes && topic_container::is_block_topic(topic) {
                    self.compile_block_topic(topic);
                } else {
                    self.compile_expr(topic);
                    if matches!(topic, Expr::MethodCall { args, .. }
                        if args.is_empty() || Self::is_accessor_shaped_arg(topic))
                    {
                        // An `is rw` accessor answers the attribute's
                        // container, as for the statement `given`.
                        self.mark_trailing_method_call_as_accessor_ref();
                    }
                    if let Some(source_name) = topic
                        .container_var_key()
                        .or_else(|| self.sigilless_local_container_name(topic))
                        // `do given my $x = 5 { $_++ }`: the variable declared.
                        .or_else(|| topic_container::declared_scalar(topic).cloned())
                    {
                        tagged_source = self.tag_topic_source(&source_name, body, pointy_rw);
                    }
                }
                // A scalar placeholder in the body binds the topic, same as
                // the statement-position Given arm (`do given 5 { $^a + 1 }`).
                //
                // A `given`/`with`/`without` STATEMENT MODIFIER (including the
                // synthetic `Given` `with`/`without` desugar to) introduces no
                // block, so a placeholder in its body belongs to the enclosing
                // routine and is already bound as one of its parameters —
                // mirrors the matching `!is_statement_modifier` guard on the
                // statement-position Given arm in `stmt.rs`. Rebinding it to
                // the topic here made `sub w1 { "a=$^a" with $^n }` read the
                // topic for `$^a` instead of the sub's own first argument.
                if !is_statement_modifier {
                    // ADR-0048 D3's shared bind (mirrors the statement-position
                    // `Given` arm). `Dup` only when a scalar placeholder will
                    // consume the copy -- the topic must stay on the stack for
                    // `OpCode::DoGivenExpr`.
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
                // The block's own `my` ends with it (#23440). A placeholder
                // is a parameter of this block, not of a `do` inside it.
                let scoped_body = (!is_statement_modifier
                    && !Self::inlined_body_binds_supplied_value(body))
                .then(|| super::body_scans::scope_dynamic_branch(body, true))
                .flatten();
                let body = scoped_body.as_ref().unwrap_or(body);
                // ADR-19613, as the statement `Given` arm. Only a bare
                // variable topic is writable; anything else is read-only, and
                // a bare `$_` argument in the body is passed as a value.
                let topic_readonly = !choice_topic && !matches!(topic, Expr::Var(_));
                let topic_slot = if restore_outer_topic || has_element_source {
                    None
                } else {
                    self.alloc_topic_slot(body, topic_readonly, element_tagged)
                };
                let inline_given = topic_slot.is_some()
                    && !self.branch_takes_names_back(body)
                    && !Self::has_let_deep(body)
                    && !Self::has_catch_or_control(body)
                    && !Self::given_body_needs_phaser_scope(body);
                let given_idx = if inline_given {
                    self.code.emit(OpCode::GivenEnter {
                        slot: topic_slot.unwrap(),
                        topic_readonly,
                        tagged_source,
                        catch: None,
                    })
                } else {
                    self.code.emit(OpCode::DoGivenExpr {
                        body_end: 0,
                        restore_outer_topic,
                        topic_slot,
                        pointy_rw,
                    })
                };
                let topic_native = self.native_item_type(topic);
                let topic_scope = self.enter_topic_slot_scope(
                    topic_slot,
                    topic_readonly,
                    matches!(super::topic_choice::peel_grouped(topic), Expr::Literal(_)),
                );
                let outer_native = self.enter_native_topic(topic_native);
                let outer_when = self.enter_barrier_block(body);
                let succeed_taker = self.emit_succeed_taker(body);
                let is_statement_modifier = *is_statement_modifier;
                // The `given` op itself is where a clause of the body ends.
                self.with_value_let_frame(body, |c| {
                    if is_statement_modifier {
                        c.compile_modifier_body_value(body)
                    } else if Self::given_body_needs_phaser_scope(body) {
                        // A block scope of its own, as the statement `Given`.
                        c.compile_phaser_branch(body, PhaserBlockResult::Push)
                    } else {
                        c.compile_block_inline(body)
                    }
                });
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
            // A sigil-less target is a term (ADR-12441): the statement
            // compiler resolves its key.
            Stmt::Assign {
                name,
                target_is_sigilless: true,
                ..
            } => {
                self.compile_stmt(stmt);
                self.emit_tail_var_stmt_value(stmt, name, true);
            }
            Stmt::Assign { name, expr, .. } => {
                // do $var = expr -> returns the assigned value
                self.compile_expr(expr);
                // An `@` target whose RHS is a `$` scalar variable itemizes,
                // exactly as the statement-position store does — without it the
                // same assignment flattened only when written where its result
                // is consumed.
                self.emit_array_target_itemize(name, expr);
                // Duplicate the value so we can assign AND return it
                self.code.emit(OpCode::Dup);
                self.emit_set_named_var(name);
            }
            // The once-evaluated condition of a `with`/`without`/`orwith`
            // (`with_desugar`: `(my $__with_tmp_N = X).defined`). The temp is
            // a compiler temporary nothing reaches by name, so it lives in a
            // local slot, stored raw: no Scalar itemization (`with (1,2,3) ->
            // @m` binds the List), no Proxy FETCH (`with lv() { $_ = 'a' }`
            // reaches its STORE) and none of a user declaration's bookkeeping.
            // It used to be an env-only variable, which cost a by-name
            // declaration, store and two by-name reads per `with` (#18208).
            Stmt::VarDecl {
                name,
                expr,
                is_state: false,
                is_our: false,
                is_dynamic: false,
                type_constraint: None,
                custom_traits,
                constant: None,
                bind: None,
                ..
            } if custom_traits.is_empty() && crate::with_desugar::is_tmp_name(name) => {
                let slot = self.declare_local(name);
                self.note_hidden_arg(name, expr);
                if Self::with_condition_is_value(expr) {
                    self.with_value_temps.insert(name.clone());
                }
                // `with obj { ... }` over a sigilless binding: the topicalizing
                // `given` reads this temp but tags `obj` as its source, so the
                // topic aliases `obj`'s container when it is bound to one
                // (#20155).
                if let Some(source) =
                    self.sigilless_local_container_name(super::topic_choice::peel_grouped(expr))
                {
                    self.with_tmp_sources.insert(name.clone(), source);
                }
                let holds_element = std::mem::take(&mut self.with_temp_holds_element);
                match self.assigned_element_source(expr) {
                    // `with (@a[$i++] = 3) { $_ = 4 }`: the element.
                    Some(element @ (Expr::Index { .. } | Expr::MultiDimIndex { .. })) => {
                        self.compile_element_reference(&element);
                    }
                    Some(result) => self.compile_choice_operand(&result, false),
                    // `with OUTER::<$x> { ... }`: the topic is the variable.
                    None if Self::is_outer_entry(expr) => self.compile_outer_entry_cell(expr),
                    // `with DYNAMIC::<$*x>`, `with $::($name)`.
                    // `with $o.a = 3 { $_ = 4 }`: the attribute.
                    None if (Self::names_symbolic_variable(expr)
                        || holds_element && Self::assigns_through_accessor(expr))
                        && let Some(source) = self.symbolic_container_source(expr) =>
                    {
                        self.compile_return_rw_arg(&source);
                    }
                    None if holds_element && self.is_element_loop_source(expr.peel_parens()) => {
                        // A bare value (`with (1, 2)[0]`) refuses a write.
                        self.with_value_temps.insert(name.clone());
                        self.compile_element_reference(expr.peel_parens());
                    }
                    // `with do { $y } { $_ = 3 }`, `with $y.item { $_ = 3 }`.
                    None if holds_element && topic_container::is_block_topic(expr) => {
                        self.compile_block_topic(expr);
                    }
                    None if holds_element && Self::container_behind_item(expr).is_some() => {
                        self.compile_return_rw_arg(expr.peel_parens());
                    }
                    None => self.compile_expr(expr),
                }
                // A method call condition (`with $obj.attr`) asks an `is rw`
                // accessor for the attribute's container, which the raw store
                // keeps for the topic to alias (#20067), as `given` does.
                if matches!(expr, Expr::MethodCall { args, .. }
                    if args.is_empty() || Self::is_accessor_shaped_arg(expr))
                {
                    self.mark_trailing_method_call_as_accessor_ref();
                }
                self.code.emit(OpCode::SetLocalRaw(slot));
                self.code.emit(OpCode::GetLocal(slot));
            }
            // `(my $x := my $y = 3)`: the statement form binds to the variable
            // declared on the right; the expression is that variable.
            Stmt::VarDecl {
                name,
                expr: Expr::DoStmt(source),
                bind: Some(crate::ast::bind_decl::BindKind::Scalar),
                marks,
                ..
            } if !marks.sigilless_decl
                && !name.starts_with(['@', '%', '&'])
                && matches!(source.as_ref(), Stmt::VarDecl { .. }) =>
            {
                self.compile_stmt(stmt);
                self.emit_get_named_var(name);
            }
            // `(our $x = 5)`, `our $c++`: the package variable is one cell,
            // which the statement form installs under the lexical name and the
            // package's; the expression is that variable (#23620).
            Stmt::VarDecl {
                name,
                is_our: true,
                is_state: false,
                is_dynamic: false,
                type_constraint,
                custom_traits,
                constant: None,
                bind: None,
                marks,
                ..
            } if custom_traits.is_empty()
                && marks.is_plain()
                && !name.starts_with(['@', '%', '&'])
                && !type_constraint
                    .as_deref()
                    .is_some_and(|tc| self.is_native_type_constraint(tc)) =>
            {
                self.compile_stmt(stmt);
                self.emit_get_named_var(name);
            }
            // `if (my &f = …)`: the statement form declares it where a call
            // of `f` finds it.
            Stmt::VarDecl {
                name,
                is_our: false,
                is_dynamic: false,
                type_constraint: None,
                custom_traits,
                has_initializer: true,
                constant: None,
                bind: None,
                anonymous: false,
                ..
            } if custom_traits.is_empty()
                && name.starts_with('&')
                && !self.promoted_expr_decl_names.contains(name) =>
            {
                self.compile_stmt(stmt);
                self.compile_expr(&Expr::CodeVar(name[1..].to_string()));
            }
            // `(constant $q = 5)`: the declaration, and then the constant. It
            // gets a slot of its own, which hides an enclosing `$q` (#25706).
            Stmt::VarDecl {
                name,
                constant: Some(_),
                anonymous: false,
                marks,
                ..
            } if marks.term == crate::ast::var_marks::TermMark::No
                && !name.starts_with('&')
                && !name.contains("__ANON")
                && !self.promoted_expr_decl_names.contains(name) =>
            {
                self.compile_stmt(stmt);
                self.compile_expr(&match name.strip_prefix(['@', '%']) {
                    Some(bare) if name.starts_with('@') => Expr::ArrayVar(bare.to_string()),
                    Some(bare) => Expr::HashVar(bare.to_string()),
                    None => Expr::Var(name.clone()),
                });
            }
            Stmt::VarDecl {
                name,
                expr,
                is_state,
                anonymous,
                is_our,
                is_dynamic: ast_is_dynamic,
                type_constraint,
                custom_traits,
                has_initializer,
                constant,
                bind,
                marks,
                where_constraint,
                ..
            } => {
                let anonymous_scalar = *anonymous && !name.starts_with(['@', '%', '&']);
                // `use variables :D/:U`'s implicit smiley (#9990).
                let pragma_type_constraint = self
                    .variables_pragma_constraint(
                        name,
                        *is_our,
                        type_constraint.as_deref(),
                        *constant,
                    )
                    .map(Some);
                let type_constraint = pragma_type_constraint.as_ref().unwrap_or(type_constraint);
                let named_coercion = Self::named_coercion_constraint(type_constraint);
                let type_constraint = named_coercion.as_ref().unwrap_or(type_constraint);
                let captured_type = type_constraint
                    .as_deref()
                    .filter(|tc| tc.starts_with("::") || tc.contains("(::?CLASS"))
                    .map(|tc| Some(self.captured_decl_type(tc)));
                let type_constraint = captured_type.as_ref().unwrap_or(type_constraint);
                let where_type = self
                    .where_constraint_subset(name, where_constraint.as_deref(), type_constraint)
                    .map(Some);
                let type_constraint = where_type.as_ref().unwrap_or(type_constraint);
                // Record this inline declaration (`(my $x = ...)`, `(state $a)`)
                // for an enclosing scope-isolating do-block.
                self.record_block_decl(name);
                // ...and for the free-variable analysis, which would otherwise
                // read the env-only store as a write to an enclosing same-named
                // lexical. See `CompiledCode::expr_declared_syms`.
                let is_promoted = self.promoted_expr_decl_names.contains(name);
                if !is_promoted {
                    self.code
                        .expr_declared_syms
                        .insert(crate::symbol::Symbol::intern(name));
                }
                let is_dynamic = *ast_is_dynamic || self.var_is_dynamic(name);
                // A `constant` declared in expression position (`(constant $ =
                // EXPR)`, `f((constant FOO = EXPR))`) binds its value like `:=`
                // rather than assigning it: Raku constants have no Scalar
                // container, so a List/Array/Blob initializer must not be
                // itemized. The statement-position path (`compile_stmt`)
                // already emits `MarkConstantContext` before its store for
                // exactly this reason; this arm compiles the very same
                // `Stmt::VarDecl` shape when the declaration appears inline, so
                // it must emit the same mark before its own scalar stores below
                // — see the `MarkVarDeclContext` sites in the non-@/% branch.
                // Without it, `(constant $ = blob32.new: ...)` used directly as
                // a call argument got boxed into a Scalar item, and a zip
                // operator (or anything else reading it as a list) saw a
                // one-element list instead of the constant's real elements
                // (found via Digest::PSHA1's SHA-1 dependency, whose `sha1-block`
                // reduce accumulator is exactly such a constant).
                let is_constant_decl = constant.is_some();
                let shadows_outer = self.enclosing_local_names.contains(name)
                    || self.enclosing_scope_may_declare(name)
                    || self.local_scopes.len() >= 2
                        && self.local_scopes[..self.local_scopes.len() - 1]
                            .iter()
                            .any(|scope| scope.contains_key(name));
                let predeclared_shadow = self
                    .local_scopes
                    .last()
                    .and_then(|scope| scope.get(name))
                    .is_some_and(Option::is_some);
                // A shadowing expression-position declaration is lexical just
                // like the statement form. Give it a declaration slot before its
                // initializer is compiled, preventing an inherited same-named binding
                // (including a captured ContainerRef cell) from being overwritten.
                //
                // A defaulted array with an initializer (`(my @a is default(1)
                // = Nil, Any)`) also needs its slot up front: like the
                // statement form it creates the default-aware container BEFORE
                // the initializer runs (see `wants_preapply_default`).
                //
                // A `state` whose initializer itself declares a `state` cannot
                // sit behind the state guard (the inner one must run on every
                // entry), so it keeps the unguarded route.
                let nested_state_init = *is_state && Self::expr_has_state_decl(expr);
                let is_defaulted_container = !*is_our
                    && !is_constant_decl
                    && !nested_state_init
                    && (name.starts_with('@')
                        || (name.starts_with('%')
                            && !custom_traits
                                .iter()
                                .any(|(t, _)| Self::is_type_named_trait(t))))
                    && custom_traits.iter().any(|(t, _)| t == "default");
                let wants_preapply_default = is_defaulted_container && *has_initializer;
                let decl_slot = if !*is_our && !is_promoted && predeclared_shadow {
                    self.local_map.get(name).copied()
                } else if !*is_our
                    && !is_promoted
                    && (shadows_outer
                        // With or without an initializer: the anonymous ones
                        // of one expression share a name, and a store by name
                        // does not reach the slot another of them took.
                        || is_defaulted_container
                        || Self::container_slot_read_applies(name)
                        || (name.starts_with('@')
                            && crate::str_scan::has_anon_marker(name)
                            && type_constraint.as_ref().is_some_and(|tc| {
                                crate::native_types::is_native_array_element_type(
                                    &self.resolve_type_alias_constraint(tc),
                                )
                            }))
                        || is_constant_decl
                        || Self::is_scalar_bind_decl(name, *bind)
                        || Self::expr_scalar_decl_takes_slot(
                            name,
                            *is_state,
                            anonymous_scalar,
                            custom_traits.is_empty(),
                        )
                        || self.call_arg_decl_slots.contains(name))
                {
                    // ADR-0039 slice 2: a container declaration in expression
                    // position must take the slot its own READS resolve to —
                    // see `Compiler::container_slot_read_applies`. Without it
                    // `(my @a)` stored into `env` alone while a popped
                    // sibling's slot answered every read of the name.
                    //
                    // A `constant` decl needs a local slot too, for a
                    // different reason: only the `SetLocal` store path reads
                    // `MarkConstantContext` (via `mark_ctx.consume_for_store`)
                    // to skip Scalar-container itemization. `SetGlobal` (what
                    // a slot-less declaration falls through to below) has no
                    // such check, so an unslotted `(constant $ = EXPR)` got
                    // itemized like a plain `my $x = EXPR` — see the
                    // `is_constant_decl` comment above.
                    self.keep_my_and_our_slots_apart(name, false);
                    Some(match *is_state {
                        true => self.declare_state_local(name, marks),
                        false => self.declare_marked_local(name, marks),
                    })
                } else {
                    None
                };
                if decl_slot.is_some() {
                    let name_idx = self.code.add_constant(Value::str(name.clone()));
                    self.code.emit(OpCode::SetVarDynamic {
                        name_idx,
                        dynamic: is_dynamic,
                        local_slot: decl_slot,
                        reset: if !*is_state
                            && !*is_our
                            && !is_constant_decl
                            && !name.starts_with('@')
                            && !name.starts_with('%')
                        {
                            DeclReset::Fresh
                        } else {
                            DeclReset::Keep
                        },
                        type_follows: false,
                        bind_declaration: false,
                        shadows_by_name: false,
                    });
                    // As the statement form says: this slot has no constraint,
                    // whatever an enclosing variable of the name has.
                    if type_constraint.is_none() && !name.starts_with(['@', '%']) {
                        self.note_untyped_local_declaration(name);
                    }
                }
                // The pre-created default container makes the store see the
                // default, so an explicit `Any` element stays `Any` while a
                // `Nil` one becomes the default (as for the statement form).
                let preapply_default = wants_preapply_default && decl_slot.is_some();
                // Of a trait written twice, the later one counts.
                let default_trait_expr = custom_traits
                    .iter()
                    .rev()
                    .find_map(|(t, a)| (t == "default").then_some(a.as_ref()))
                    .flatten();
                // A computed Nil (`f(my Int $x is default(3) = g())`) stands for
                // the default, but the type check would turn it into the type
                // object, which the slot then keeps, and so would
                // registering the type. Do both on the value the default trait
                // leaves instead. A coercion type converts in
                // the check, so it keeps the check before the store.
                let check_after_default = decl_slot.is_some()
                    && default_trait_expr.is_some()
                    && !*is_state
                    && !*is_our
                    && !is_constant_decl
                    && !name.starts_with(['@', '%', '&'])
                    && *bind != Some(crate::ast::bind_decl::BindKind::Scalar)
                    && type_constraint
                        .as_ref()
                        .is_some_and(|tc| !tc.contains('(') && !self.is_native_type_constraint(tc));
                let mark_explicit_local_init = decl_slot.is_some()
                    && *has_initializer
                    && (preapply_default || !custom_traits.iter().any(|(t, _)| t == "default"));
                // Expression-position scalar declarations normally emit their
                // `SetVarDynamic` after the initializer so the declaration's
                // value can be returned through the env-only path. Reset the
                // ordinary `my` binding before evaluating the initializer too,
                // otherwise a failed initializer leaves a prior loop
                // iteration's value in the env.
                if decl_slot.is_none()
                    && !*is_state
                    && !*is_our
                    && !is_constant_decl
                    && !name.starts_with('@')
                    && !name.starts_with('%')
                {
                    let name_idx = self.code.add_constant(Value::str(name.clone()));
                    self.code.emit(OpCode::SetVarDynamic {
                        name_idx,
                        dynamic: is_dynamic,
                        local_slot: None,
                        reset: DeclReset::Fresh,
                        type_follows: false,
                        bind_declaration: false,
                        shadows_by_name: false,
                    });
                }
                // my $x = expr in expression context -> declare, assign, return value
                if *is_state {
                    // `(state @a is default(D) = RHS)`: the default-aware
                    // container exists before the initializer runs, exactly as
                    // in the statement form, so the expression's value is that
                    // container and not the raw initializer list. The whole
                    // sequence sits behind the state guard: every store to a
                    // `state` slot is published to the state store
                    // (`publish_state_local`), so re-running the pre-created
                    // container and the initializer store on a later call
                    // would overwrite the persisted value.
                    // As in the statement form, the guard also skips the
                    // initializer on a later run, so its side effects happen
                    // once (`sub f { (state $x = ++$i) }`, #22971); a nested
                    // state declaration in the initializer needs its own
                    // `StateVarInit` to run every time.
                    let state_guard = if preapply_default || !Self::expr_has_state_decl(expr) {
                        let key_sym = self.state_var_key(name, marks, self.code.ops.len());
                        let guard_idx = self.code.emit(OpCode::StateVarInitGuard(key_sym, 0));
                        Some((guard_idx, key_sym))
                    } else {
                        None
                    };
                    if preapply_default && let Some(slot) = decl_slot {
                        let name_idx = self.code.add_constant(Value::str(name.clone()));
                        self.emit_default_before_initializer(
                            name_idx,
                            slot,
                            name.starts_with('%'),
                            default_trait_expr,
                        );
                    }
                    // Register the declared type constraint BEFORE the init,
                    // exactly as the statement-position decl does: assignments
                    // must re-check it, and `StateVarInit` reads it to keep a
                    // constrained scalar out of the ContainerRef cell
                    // (`(state buf32 $w .= new)[$j] = ...` — Digest's SHA2).
                    if let Some(tc) = type_constraint {
                        let name_idx = self.code.add_constant(Value::str(name.clone()));
                        let tc_idx = self.code.add_constant(Value::str(tc.clone()));
                        self.emit_set_var_type(name, name_idx, tc_idx, *is_our);
                    }
                    // An untyped scalar starts out as the `Any` type object.
                    let starts_as_any = !*has_initializer
                        && type_constraint.is_none()
                        && !name.starts_with(['@', '%', '&'])
                        && Self::is_synthesized_decl_default(expr)
                        && default_trait_expr.is_none();
                    if starts_as_any {
                        self.compile_expr(&Self::any_type_object_expr());
                    } else {
                        self.compile_expr(expr);
                    }
                    let slot = decl_slot.unwrap_or_else(|| self.alloc_local(name));
                    if preapply_default {
                        self.emit_state_store_into_defaulted(slot);
                    }
                    self.emit_state_shape_mark(
                        name,
                        marks.shaped || !*has_initializer,
                        default_trait_expr.is_some(),
                    );
                    let ip = self.code.ops.len();
                    let key_sym = if let Some((guard_idx, key_sym)) = state_guard {
                        // A taken guard lands on the `StateVarInit` below.
                        self.code.ops[guard_idx] = OpCode::StateVarInitGuard(key_sym, ip as u32);
                        key_sym
                    } else {
                        self.state_var_key(name, marks, ip)
                    };
                    self.code.state_locals.push((slot as usize, key_sym));
                    self.code.emit(OpCode::StateVarInit(slot, key_sym));
                    self.code.emit(OpCode::GetLocal(slot));
                } else if name.starts_with('@') || name.starts_with('%') {
                    // A container decl WITH an explicit initializer (`my @o = $x`)
                    // must RE-ASSIGN on every evaluation, so `(my @o = $x)` in a
                    // loop yields the current `$x` rather than a value frozen at
                    // the first iteration. A BARE container decl (`my @a`) keeps
                    // the "initialize once per declaration site" behavior (via the
                    // `__do_decl_init` marker), so repeated evaluation reuses the
                    // current lexical value instead of resetting it.
                    let has_initializer = *has_initializer;
                    let marker_name = format!("__do_decl_init_{}", super::compile_session::mint());
                    let marker_slot = self.alloc_local(&marker_name);
                    let jump_have_value = if has_initializer || self.in_real_loop_body {
                        None
                    } else {
                        self.code.emit(OpCode::GetLocal(marker_slot));
                        let j = self.code.emit(OpCode::JumpIfNotNil(0));
                        self.code.emit(OpCode::Pop);
                        Some(j)
                    };
                    // Native array storage must be selected before SetLocal
                    // receives the initializer. A post-store SetVarType would
                    // try to retrofit a boxed Array instead of converting its
                    // elements into native-width storage.
                    if name.starts_with('@')
                        && let Some(tc) = type_constraint
                        && crate::native_types::is_native_array_element_type(
                            &self.resolve_type_alias_constraint(tc),
                        )
                        && !custom_traits.iter().any(|(t, _)| t == "default")
                    {
                        let name_idx = self.code.add_constant(Value::str(name.clone()));
                        let tc_idx = self.code.add_constant(Value::str(tc.clone()));
                        self.emit_set_var_type(name, name_idx, tc_idx, *is_our);
                    }
                    // Register the declared type constraint BEFORE the
                    // initializer assignment, so the assignment's coercion and
                    // container tagging see THIS declaration's constraint — not
                    // a stale one left on the shared name by a previous
                    // expression-position declaration (`$(my Mu %{Mu} = :k<v>)`
                    // EVAL'd after `(my Int %{Int} = 1 => 2)` reuses
                    // `%__ANON_HASH__`, and the stale `Int` constraint would
                    // reject the new values). The post-assignment `SetVarType`
                    // below still runs to re-tag the stored value.
                    if let Some(pre_tc) = self.expr_decl_settable_constraint(name, type_constraint)
                    {
                        let name_idx = self.code.add_constant(Value::str(name.clone()));
                        let tc_idx = self.code.add_constant(Value::str(pre_tc));
                        let tc_idx = self.written_type_constant(tc_idx);
                        self.code.emit(OpCode::SetVarType { name_idx, tc_idx });
                    } else if type_constraint.is_none() && !name.contains("__ANON") {
                        // An UNTYPED expression-position declaration must clear a
                        // stale constraint the bare-name-keyed registry holds from
                        // an unrelated earlier lexical (a module sub's
                        // `my Int @r` made the test script's `(my @r = ...)`
                        // reject its rows — Text::CSV t/79_callbacks.t). The
                        // statement-position decl clears via SetVarDynamic, which
                        // this path never emits; an empty constraint means CLEAR.
                        let name_idx = self.code.add_constant(Value::str(name.clone()));
                        let tc_idx = self.code.add_constant(Value::str(String::new()));
                        self.code.emit(OpCode::SetVarType { name_idx, tc_idx });
                    }
                    if *is_our && !has_initializer && Self::is_synthesized_decl_default(expr) {
                        // A BARE `our` container declaration loads the package
                        // variable rather than the synthesized empty default, so
                        // an earlier write survives the declaration — the
                        // expression-position twin of the statement path's
                        // `is_our_bare_decl` (#7953). `GetOurVar` answers the
                        // sigil's empty container when nothing is stored yet.
                        let qualified = self.qualify_our_variable_name(name);
                        let idx = self.code.add_constant(Value::str(qualified));
                        self.code.emit(OpCode::GetOurVar(idx));
                    } else {
                        if preapply_default && let Some(slot) = decl_slot {
                            let name_idx = self.code.add_constant(Value::str(name.clone()));
                            self.emit_default_before_initializer(
                                name_idx,
                                slot,
                                name.starts_with('%'),
                                default_trait_expr,
                            );
                        }
                        self.compile_expr(expr);
                    }
                    // An `@` declaration whose RHS is a `$` scalar variable
                    // itemizes, exactly as the statement-position store does:
                    // `(my @i = $c)` must be one element, like `my @j = $c`.
                    self.emit_array_target_itemize(name, expr);
                    // Match statement-position declarations: TypeCheck converts
                    // each element before the array reaches its container. In
                    // particular, native int arrays must wrap out-of-range
                    // values even when the declaration is used as an expression.
                    if name.starts_with('@')
                        && let Some(tc) = type_constraint
                        && !custom_traits.iter().any(|(t, _)| t == "default")
                    {
                        let tc_idx = self.checked_type_constant(tc);
                        let name_idx = self.code.add_constant(Value::str(name.clone()));
                        self.code.emit(OpCode::TypeCheck(
                            tc_idx,
                            Some(name_idx),
                            has_initializer,
                            false,
                        ));
                    }
                    // Re-clear AFTER the initializer: evaluating the RHS can call
                    // into code that declares its own typed same-named lexical
                    // (Text::CSV's `my Int @r = @!crange` runs inside
                    // `getline_all`), re-registering the bare-name constraint the
                    // pre-clear just removed — the SetGlobal below must not see it.
                    if type_constraint.is_none()
                        && !name.contains("__ANON")
                        && self
                            .expr_decl_settable_constraint(name, type_constraint)
                            .is_none()
                    {
                        let name_idx = self.code.add_constant(Value::str(name.clone()));
                        let tc_idx = self.code.add_constant(Value::str(String::new()));
                        self.code.emit(OpCode::SetVarType { name_idx, tc_idx });
                    }
                    let name_idx = self.code.add_constant(Value::str(name.clone()));
                    // Mark a fresh declaration so SetGlobal creates a NEW container
                    // (not an in-place reuse of the previous evaluation's), keeping
                    // `push @a2, my @o = $_` iterations independent. A BARE decl
                    // (`(my @a)`) is marked too so `use strict` accepts the
                    // declaring write; its fresh-container detach is a no-op (the
                    // marker-slot cache path reuses the stored value regardless).
                    if mark_explicit_local_init {
                        self.code.emit(OpCode::MarkExplicitInitializerContext);
                    }
                    // The pre-created container is stored INTO, not replaced: a
                    // declaration mark would make the store build a fresh
                    // container and lose the default.
                    if !preapply_default {
                        self.code.emit(OpCode::MarkVarDeclContext);
                    }
                    // A shaped declaration (`(my @b[3] = <a b c>)`) keeps its
                    // declared shape; mark it so the `SetLocal` store does not
                    // strip the shape the way an unshaped value-copy
                    // (`my @u = @shaped`) does. The statement-position decl
                    // emits the identical mark. Only reachable since ADR-0039
                    // slice 2 gave a plain container decl in expression
                    // position a slot: the `SetGlobal` route never needed it
                    // (`roast/S06-signature/shape.t` 36-37).
                    if decl_slot.is_some() && marks.shaped {
                        self.code.emit(OpCode::MarkShapedDeclContext);
                    }
                    // As the statement-position decl does: a custom container
                    // trait (`is List`, a class with its own `STORE`) is fed the
                    // initializer as written, so keep the raw value for
                    // `ApplyVarTrait` before `SetLocal` coerces it. Only an
                    // argument-less trait is applied below; one taking an
                    // argument gets the mark but no raw copy, which nothing
                    // here would consume.
                    let container_decl = name.starts_with('@') || name.starts_with('%');
                    // A declaration without an initializer has nothing to feed
                    // it: `f (my @x is C), 1` starts with an empty `C`.
                    let mut raw_init_pending = has_initializer
                        && container_decl
                        && custom_traits
                            .iter()
                            .any(|(t, a)| a.is_none() && Self::is_type_named_trait(t));
                    if has_initializer
                        && container_decl
                        && custom_traits
                            .iter()
                            .any(|(t, _)| Self::is_type_named_trait(t))
                    {
                        let trait_name_idx = self.type_named_trait_const(custom_traits);
                        self.code.emit(OpCode::StashVarDeclInit {
                            keep_raw: raw_init_pending,
                            hash: name.starts_with('%'),
                            trait_name_idx,
                        });
                    }
                    if let Some(slot) = decl_slot {
                        if Self::declares_quant_hash(name, custom_traits) {
                            self.code.emit(OpCode::MarkBindContext);
                        }
                        self.code.emit(OpCode::SetLocal(slot));
                    } else {
                        self.emit_slotless_declaration_store(name_idx);
                    }
                    // Apply an `is default(...)` trait BEFORE reading the value back,
                    // so the container's embedded default travels with the value
                    // returned by this expression (`(my % is default(42))`). The
                    // statement-position VarDecl applies traits via `ApplyVarTrait`;
                    // the expression path must do the same or the default is lost.
                    if !preapply_default
                        && let Some(trait_arg) = custom_traits
                            .iter()
                            .rev()
                            .find_map(|(t, a)| if t == "default" { Some(a) } else { None })
                    {
                        if let Some(arg) = trait_arg {
                            let escaping = Self::is_closure_literal_arg(arg);
                            self.with_escape(escaping, |s| s.compile_expr(arg));
                        }
                        let trait_name_idx =
                            self.code.add_constant(Value::str("default".to_string()));
                        self.code.poison_declared_constraint(name);
                        self.code.emit(OpCode::ApplyVarTrait {
                            name_idx,
                            trait_name_idx,
                            has_arg: trait_arg.is_some(),
                            slot: decl_slot,
                            raw_init: false,
                            scope: if *is_our
                                && !has_initializer
                                && Self::is_synthesized_decl_default(expr)
                            {
                                crate::opcode::VarDeclScope::OurBare
                            } else {
                                crate::opcode::VarDeclScope::of(*is_our, *is_state)
                            },
                        });
                    }
                    // Tag the container's element-type metadata so `.of` survives
                    // (and the missing-element default is the element type) when a
                    // typed array/hash is declared in EXPRESSION position
                    // (`my $x = (my Str @c)`, `gen my Int %i`, `$(my Int %)`). The
                    // statement-position VarDecl emits the same `SetVarType`; without
                    // it the expr path left `@c.of`/`%i.of` = Mu and a missing typed-
                    // hash key returned `Any` instead of the value-type default.
                    // Boxed element types only: native `int`/`num`/`str` change the
                    // storage and would panic in the auto-vivify here.
                    // Before the other traits: a role one mixes in owns the container
                    // from then on, as after a declaration statement.
                    if let Some(post_tc) = self.expr_decl_settable_constraint(name, type_constraint)
                    {
                        let tc_idx = self.code.add_constant(Value::str(post_tc));
                        let tc_idx = self.written_type_constant(tc_idx);
                        self.code.emit(OpCode::SetVarType { name_idx, tc_idx });
                    }
                    // Every OTHER named trait, for the same reason: a CONTAINER
                    // trait (`is SetHash`, `is BagHash`, `is Buf`, a custom
                    // container class) replaces the declared container, so a
                    // declaration whose value this expression returns -- the tail
                    // statement of a `do` block, most visibly -- has to have it
                    // applied before the read-back below, or the block's result is
                    // the un-coerced `Hash`. Traits taking an argument are left to
                    // the statement path: their argument would have to be compiled
                    // onto the stack here, ahead of the value this expression is
                    // building.
                    for (trait_name, trait_arg) in custom_traits {
                        if trait_name.starts_with("__")
                            || trait_name == "default"
                            || trait_arg.is_some()
                        {
                            continue;
                        }
                        let trait_name_idx = self.code.add_constant(Value::str(trait_name.clone()));
                        self.code.poison_declared_constraint(name);
                        let raw_init = raw_init_pending && Self::is_type_named_trait(trait_name);
                        raw_init_pending &= !raw_init;
                        self.code.emit(OpCode::ApplyVarTrait {
                            name_idx,
                            trait_name_idx,
                            has_arg: false,
                            slot: decl_slot,
                            raw_init,
                            scope: crate::opcode::VarDeclScope::of(*is_our, *is_state),
                        });
                    }
                    // Read back the coerced value (SetGlobal coerces list->hash for %)
                    let name_idx2 = self.code.add_constant(Value::str(name.clone()));
                    if name.starts_with('@') {
                        self.code.emit(OpCode::GetArrayVar(name_idx2));
                    } else {
                        self.code.emit(OpCode::GetHashVar(name_idx2));
                    }
                    if let Some(jump_have_value) = jump_have_value {
                        // Bare-decl path: cache the value in the marker so a later
                        // evaluation reuses it instead of re-initializing.
                        self.code.emit(OpCode::Dup);
                        self.code.emit(OpCode::SetLocal(marker_slot));
                        let jump_end = self.code.emit(OpCode::Jump(0));
                        self.code.patch_jump(jump_have_value);
                        self.code.emit(OpCode::Pop);
                        let name_idx = self.code.add_constant(Value::str(name.clone()));
                        if name.starts_with('@') {
                            self.code.emit(OpCode::GetArrayVar(name_idx));
                        } else {
                            self.code.emit(OpCode::GetHashVar(name_idx));
                        }
                        self.code.patch_jump(jump_end);
                    }
                    // With an initializer, the freshly re-assigned value read back
                    // above is already the result — no marker branch needed.
                } else {
                    // For `our` redeclarations with no initializer (expr is Nil),
                    // load the existing package variable value instead of Nil.
                    let is_our_redecl_nil =
                        *is_our && matches!(expr, Expr::Literal(lit) if lit.is_nil());
                    let native_default = (!name.starts_with('@')
                        && !name.starts_with('%')
                        && !name.starts_with('&')
                        && !*has_initializer
                        && Self::is_synthesized_decl_default(expr))
                    .then(|| {
                        type_constraint
                            .as_deref()
                            .and_then(|tc| self.native_default_expr_for_constraint(tc))
                    })
                    .flatten();
                    let is_code_bind = matches!(
                        bind,
                        Some(
                            crate::ast::bind_decl::BindKind::Scalar
                                | crate::ast::bind_decl::BindKind::Code
                        )
                    );
                    if is_our_redecl_nil {
                        let qualified = self.qualify_variable_name(name);
                        let idx = self.code.add_constant(Value::str(qualified));
                        self.code.emit(OpCode::GetOurVar(idx));
                    } else if name.starts_with('&')
                        && matches!(expr, Expr::Literal(lit) if lit.is_nil())
                        && !is_code_bind
                    {
                        // An uninitialized `&`-sigil var (`(my &)` / `(my &foo)`)
                        // defaults to the Callable type object, not Any/Nil.
                        self.compile_expr(&Expr::BareWord("Callable".to_string()));
                    } else if Self::uninit_untyped_scalar_defaults_to_any(
                        name,
                        expr,
                        type_constraint.as_deref(),
                        custom_traits,
                        *bind,
                        *has_initializer,
                    ) {
                        // Expression-position uninitialized untyped scalar
                        // (`(my $x)`, `(my $)`, do-block value): seed and yield
                        // the Any type object (PLAN 8.5 step 3).
                        self.compile_expr(&Self::any_type_object_expr());
                    } else if let Some(native_default) = native_default.as_ref() {
                        self.compile_expr(native_default);
                    } else if decl_slot.is_some()
                        && type_constraint.is_some()
                        && !*is_our
                        && !*is_state
                        && !name.starts_with(['@', '%', '&'])
                        && matches!(expr, Expr::Literal(lit) if lit.is_nil())
                        && let Some(default) = default_trait_expr
                    {
                        // `f(my Int $x is default(42))`: as the statement form,
                        // the slot starts with the default. A Nil store would
                        // turn into the type object before the trait applies.
                        self.compile_expr(default);
                    } else if Self::is_scalar_bind_decl(name, *bind)
                        && matches!(expr, Expr::MethodCall { .. })
                    {
                        // `(my $c := $obj.attr)`: as the statement form, flag the
                        // accessor call so an `is rw` attribute hands back its own
                        // container and the new variable aliases it.
                        self.bind_target_direct = true;
                        self.compile_call_arg(expr);
                    } else {
                        self.compile_expr(expr);
                    }
                    if type_constraint.is_none()
                        && (*has_initializer
                            || is_code_bind
                            || !Self::is_synthesized_decl_default(expr))
                    {
                        let store = if is_constant_decl {
                            CodeVarStore::Constant
                        } else if is_code_bind {
                            CodeVarStore::Bind
                        } else {
                            CodeVarStore::Assign
                        };
                        self.emit_code_var_check(name, expr, store);
                    }
                    if *is_our {
                        self.code.emit(OpCode::Dup); // for return value
                        self.code.emit(OpCode::Dup); // for SetGlobal
                        if is_constant_decl {
                            self.code.emit(OpCode::MarkConstantContext);
                        }
                        self.code.emit(OpCode::MarkVarDeclContext);
                        // A `constant` (including the anonymous `(constant $ =
                        // EXPR)` form, which compiles to `is_our: true` with
                        // name `__ANON_STATE#`) publishes via `SetGlobalRaw`,
                        // exactly like the statement-position path (stmt.rs) —
                        // `raw_mode` is what makes the general SetGlobal
                        // handler skip Scalar-container itemization for a
                        // constant's value. Plain `SetGlobal` (what
                        // `emit_set_named_var` always emits) has no such
                        // exemption, so an expression-position constant got
                        // itemized like an ordinary `my $x = EXPR`.
                        if is_constant_decl {
                            let bare_idx = self.code.add_constant(Value::str(name.clone()));
                            self.emit_publish_by_name(bare_idx, true);
                        } else {
                            self.emit_set_named_var(name);
                        }
                        let qualified = self.qualify_variable_name(name);
                        let slot_opt = self.local_map.get(name).copied();
                        if let Some(slot) = slot_opt {
                            self.code
                                .our_locals
                                .push((slot as usize, qualified.clone()));
                        }
                        let idx = self.code.add_constant(Value::str(qualified));
                        if is_constant_decl {
                            self.emit_publish_by_name(idx, true);
                        } else {
                            self.emit_our_store(idx);
                        }
                    } else {
                        // For native int types, the value may be wrapped during
                        // assignment (e.g., -1 -> 255 for uint8). We need to
                        // return the wrapped value, so emit TypeCheck (which
                        // wraps on the stack) then Dup, then store.
                        let is_native_int = type_constraint
                            .as_ref()
                            .is_some_and(|tc| self.is_native_type_constraint(tc));
                        if is_native_int {
                            let tc = self
                                .resolve_type_alias_constraint(type_constraint.as_ref().unwrap());
                            // Set type constraint so future assignments also wrap
                            let name_idx2 = self.code.add_constant(Value::str(name.clone()));
                            let tc_idx = self.code.add_constant(Value::str(tc.clone()));
                            self.emit_set_var_type(name, name_idx2, tc_idx, false);
                            // TypeCheck wraps the value on the stack for native types
                            let tc_idx2 = self.checked_type_constant(&tc);
                            self.code
                                .emit(OpCode::TypeCheck(tc_idx2, None, false, false));
                            // Now Dup the wrapped value and store
                            self.code.emit(OpCode::Dup);
                            if mark_explicit_local_init {
                                self.code.emit(OpCode::MarkExplicitInitializerContext);
                            }
                            if is_constant_decl {
                                self.code.emit(OpCode::MarkConstantContext);
                            }
                            self.code.emit(OpCode::MarkVarDeclContext);
                            self.emit_set_named_var(name);
                        } else {
                            let is_nil_literal = matches!(expr, Expr::Literal(lit) if lit.is_nil());
                            if let Some(tc) = type_constraint
                                && is_nil_literal
                            {
                                // `my T $x = Nil` (or an uninitialized `my T $x`)
                                // in expression position: register the constraint
                                // and store, so SetLocal resets Nil to the
                                // constraint's nominal type object, then read the
                                // stored value back as the expression result
                                // (e.g. `(my Str $x = Nil)` evaluates to `(Str)`).
                                // Routing through SetLocal's reset (rather than a
                                // TypeCheck on the stack) avoids evaluating a
                                // subset's `where` predicate against Nil.
                                let name_idx2 = self.code.add_constant(Value::str(name.clone()));
                                let tc_idx = self.code.add_constant(Value::str(tc.clone()));
                                // As in the statement form, a default trait's
                                // type is registered after the default (below).
                                if decl_slot.is_none() || default_trait_expr.is_none() {
                                    self.emit_set_var_type(name, name_idx2, tc_idx, false);
                                }
                                if mark_explicit_local_init {
                                    self.code.emit(OpCode::MarkExplicitInitializerContext);
                                }
                                if is_constant_decl {
                                    self.code.emit(OpCode::MarkConstantContext);
                                }
                                self.code.emit(OpCode::MarkVarDeclContext);
                                self.emit_set_named_var(name);
                                self.emit_get_named_var(name);
                            } else if type_constraint.is_none()
                                && is_nil_literal
                                && *has_initializer
                                && *bind != Some(crate::ast::bind_decl::BindKind::Scalar)
                                && !custom_traits.iter().any(|(t, _)| t == "default")
                                && !name.starts_with('@')
                                && !name.starts_with('%')
                                && !name.starts_with('&')
                                && !anonymous_scalar
                            {
                                // Untyped `(my $x = Nil)` with an EXPLICIT Nil
                                // initializer: assignment of Nil resets a fresh
                                // untyped scalar to Any (S02-types/nil.t 21) —
                                // store and yield Any directly (the plain
                                // SetLocal emitted here has no vardecl reset
                                // path). Uninitialized `(my $x)` keeps its
                                // synthesized-Nil path, `:=` binds keep Nil, and
                                // an `is default(...)` decl is re-read after the
                                // trait applies (below).
                                self.code.emit(OpCode::Pop);
                                self.compile_expr(&Expr::BareWord("Any".to_string()));
                                if decl_slot.is_none() {
                                    self.code.emit(OpCode::Dup);
                                }
                                if mark_explicit_local_init {
                                    self.code.emit(OpCode::MarkExplicitInitializerContext);
                                }
                                if is_constant_decl {
                                    self.code.emit(OpCode::MarkConstantContext);
                                }
                                self.code.emit(OpCode::MarkVarDeclContext);
                                self.emit_set_named_var(name);
                                if decl_slot.is_some() {
                                    self.emit_get_named_var(name);
                                }
                            } else {
                                // Enforce a scalar type constraint in expression
                                // position too (e.g. a bare `my Str $x := 3` whose
                                // value is the program result).
                                if let Some(tc) = type_constraint {
                                    // The store must see this declaration's
                                    // constraint when a computed initializer is
                                    // Nil, so it can reset the scalar to its
                                    // type object before the expression reads
                                    // the stored value back. As in the statement
                                    // form, a default trait registers its type
                                    // only after the default has been applied.
                                    if *bind != Some(crate::ast::bind_decl::BindKind::Scalar)
                                        && !custom_traits.iter().any(|(t, _)| t == "default")
                                    {
                                        let name_idx =
                                            self.code.add_constant(Value::str(name.clone()));
                                        let tc_idx = self.code.add_constant(Value::str(tc.clone()));
                                        self.emit_set_var_type(name, name_idx, tc_idx, false);
                                    }
                                    let tc_idx = self.checked_type_constant(tc);
                                    let display_name = format!("${}", name);
                                    let var_name_idx =
                                        self.code.add_constant(Value::str(display_name));
                                    let is_bind =
                                        *bind == Some(crate::ast::bind_decl::BindKind::Scalar);
                                    if is_bind {
                                        self.code.emit(OpCode::TypeCheckBind(
                                            tc_idx,
                                            Some(var_name_idx),
                                        ));
                                    } else if !check_after_default {
                                        // Reached only when `expr` is not a Nil
                                        // literal (see `is_nil_literal` above),
                                        // so this is always a genuine explicit
                                        // initializer expression.
                                        self.code.emit(OpCode::TypeCheck(
                                            tc_idx,
                                            Some(var_name_idx),
                                            true,
                                            false,
                                        ));
                                    }
                                }
                                if mark_explicit_local_init {
                                    self.code.emit(OpCode::MarkExplicitInitializerContext);
                                }
                                if is_constant_decl {
                                    self.code.emit(OpCode::MarkConstantContext);
                                }
                                self.code.emit(OpCode::MarkVarDeclContext);
                                // An expression-position scalar bind
                                // (`(my $p := EXPR)`) aliases the value, exactly
                                // like the statement form: mark it so the store
                                // does not itemize a Positional (#9262 --
                                // `@a = $p` flattened as a statement but kept a
                                // one-element chunk nested inside a closure's
                                // `(my $p := ...) =:= IterationEnd ?? () !! $p`).
                                if !name.starts_with('@')
                                    && !name.starts_with('%')
                                    && *bind == Some(crate::ast::bind_decl::BindKind::Scalar)
                                {
                                    self.code.emit(OpCode::MarkScalarBindContext);
                                }
                                self.emit_set_named_var(name);
                                // Read the value back rather than `Dup`-ing the
                                // pre-store value: `emit_set_named_var` itemizes
                                // an Array/Hash/Slip/Seq/Range initializer (the
                                // same `itemize_scalar_store` the statement-form
                                // `SetLocal`/`SetGlobal` paths run), so a `Dup`
                                // taken before the store left this expression's
                                // value un-itemized -- `(my $x = [1, 2]).raku`
                                // rendered `[1, 2]` instead of rakudo's
                                // `$[1, 2]` (#8491). The re-read costs one more
                                // op than the old `decl_slot`-gated `Dup`, but is
                                // correct in both the local-slot and env-only
                                // (`decl_slot.is_none()`) cases alike.
                                self.emit_get_named_var(name);
                            }
                        }
                    }
                }
                let name_idx = self.code.add_constant(Value::str(name.clone()));
                if decl_slot.is_none() {
                    self.code.emit(OpCode::SetVarDynamic {
                        name_idx,
                        dynamic: is_dynamic,
                        local_slot: None,
                        reset: DeclReset::Keep,
                        type_follows: false,
                        bind_declaration: false,
                        shadows_by_name: false,
                    });
                }
                // Register a scalar type constraint AFTER `SetVarDynamic` (which
                // clears any stale same-named constraint) so it persists and is
                // enforced on *later* assignments — `(my Subset $c = 6); $c = 7`
                // and `ok my Subset $c = 6; $c = 7`. An expression-position
                // declaration is compiled here (as `DoStmt(VarDecl)`); the
                // statement-position VarDecl already emits this `SetVarType`, so
                // without it the constraint was lost whenever the declaration's
                // value was consumed (function argument / RHS of `=`). Container
                // sigils and anonymous scalars are handled by their own branches
                // above.
                if !name.starts_with('@')
                    && !name.starts_with('%')
                    && !anonymous_scalar
                    && !check_after_default
                    && let Some(tc) = type_constraint
                {
                    let svt_name_idx = self.code.add_constant(Value::str(name.clone()));
                    let svt_tc_idx = self.code.add_constant(Value::str(tc.clone()));
                    let svt_tc_idx = self.written_type_constant(svt_tc_idx);
                    self.code.emit(OpCode::SetVarType {
                        name_idx: svt_name_idx,
                        tc_idx: svt_tc_idx,
                    });
                }
                // Apply custom traits (e.g. `is default(...)`) that were
                // captured by `..` in the original pattern. Without this,
                // chained declarations like `my $b = my $d is default(42) = "foo"`
                // would lose the default trait on the inner variable.
                for (trait_name, trait_arg) in custom_traits {
                    if trait_name.starts_with("__") {
                        continue;
                    }
                    // Already applied to the pre-created container.
                    if trait_name == "default" && preapply_default {
                        continue;
                    }
                    // The `@`/`%` branch above already applied every argument-less
                    // trait (and `default`) before its read-back; applying a
                    // container trait again would STORE the instance into itself.
                    if !*is_state
                        && (name.starts_with('@') || name.starts_with('%'))
                        && (trait_arg.is_none() || trait_name == "default")
                    {
                        continue;
                    }
                    if let Some(arg) = trait_arg {
                        let escaping = Self::is_closure_literal_arg(arg);
                        self.with_escape(escaping, |s| s.compile_expr(arg));
                    }
                    let trait_name_idx = self.code.add_constant(Value::str(trait_name.clone()));
                    // Bake the same slot `emit_set_named_var` stored to (None
                    // when the value went to env via SetGlobal instead).
                    self.code.poison_declared_constraint(name);
                    self.code.emit(OpCode::ApplyVarTrait {
                        name_idx,
                        trait_name_idx,
                        has_arg: trait_arg.is_some(),
                        slot: self.local_map.get(name.as_str()).copied(),
                        raw_init: false,
                        scope: crate::opcode::VarDeclScope::of(*is_our, *is_state),
                    });
                }
                // A scalar with `is default(V)` used as an expression must
                // return the value after the trait is applied. A computed
                // initializer may yield Nil even though its AST is not a Nil
                // literal; in either case the trait can replace that value.
                let has_default_trait = custom_traits.iter().any(|(t, _)| t == "default");
                // A CONTAINER trait (`is SetHash`, `is BagHash`, `is MixHash`,
                // `is Buf`, a custom container class) REPLACES the declared
                // container, so the value this expression pushed before the
                // trait ran is stale: `(my %q is SetHash).^name` answered `Hash`
                // even though `my %q is SetHash; %q.^name` answered `SetHash`.
                // Reading the variable back after the trait is what the scalar
                // `is default(...)` case below already does; an `@`/`%`
                // declaration needs it for the same reason.
                let has_named_trait = custom_traits
                    .iter()
                    .any(|(t, _)| !t.starts_with("__") && t != "default");
                let sigil_container = name.starts_with('@') || name.starts_with('%');
                // The scalar arm is unchanged. `name` is stored SIGIL-LESS for a
                // scalar, so a length guard here would exclude a single-letter
                // one (`(my $c is default(7))` — `t/is-default-where-expr.t`);
                // it belongs on the container arm, whose names carry their
                // sigil and where it excludes the anonymous bare `@`/`%`.
                let scalar_default = has_default_trait && !sigil_container;
                let container_trait = has_named_trait && sigil_container && name.len() > 1;
                if scalar_default || container_trait {
                    self.code.emit(OpCode::Pop);
                    self.emit_get_named_var(name);
                    if check_after_default && let Some(tc) = type_constraint {
                        let tc_idx = self.code.add_constant(Value::str(tc.clone()));
                        self.emit_set_var_type(name, name_idx, tc_idx, false);
                        let var_name_idx = self.code.add_constant(Value::str(format!("${name}")));
                        let tc_idx = self.checked_type_constant(tc);
                        self.code.emit(OpCode::TypeCheck(
                            tc_idx,
                            Some(var_name_idx),
                            *has_initializer,
                            // The default is applied, so a Nil was replaced.
                            false,
                        ));
                    }
                }
                // `my $ = expr` (anonymous scalar without type constraint) returns
                // a Scalar container so the caller can store it in an immutable
                // List and later mutate the element via index assignment.
                // Typed anonymous scalars (`my num $`, `my int $`, etc.) must NOT
                // be wrapped -- their value must be used directly for numeric ops.
                // An anonymous `constant $ = expr` shares this synthetic name but
                // must ALSO stay unwrapped: a Raku constant has no Scalar
                // container at all (see `is_constant_decl` above), so wrapping it
                // here undid the unitemized `SetGlobalRaw` store just above and
                // turned a flattening consumer (e.g. a `Z` zip, or binding into a
                // typed positional parameter) into a one-item read of the whole
                // aggregate.
                let untyped = type_constraint
                    .as_deref()
                    .is_none_or(|tc| matches!(tc, "Any" | "Mu" | ""));
                let default_of = (anonymous_scalar && scalar_default)
                    .then(|| self.code.add_constant(Value::str(name.clone())));
                if anonymous_scalar
                    && untyped
                    && !is_constant_decl
                    && (std::mem::take(&mut self.anon_scalar_as_cell) || default_of.is_some())
                {
                    // The value of a Pair (`k => my $ = v`): the container
                    // itself, writable (see `Compiler::anon_scalar_as_cell`).
                    self.code.emit(OpCode::Itemize);
                    let tc_idx = self.code.add_constant(Value::str("Mu".to_string()));
                    self.code.emit(OpCode::WrapTypedContainer {
                        type_idx: tc_idx,
                        default_of,
                    });
                } else if anonymous_scalar && untyped && !is_constant_decl {
                    // See `Compiler::anon_scalar_arg`.
                    if self.anon_scalar_arg == std::ptr::from_ref(expr) as usize {
                        self.code.emit(OpCode::Itemize);
                    } else {
                        self.code.emit(OpCode::WrapScalar);
                    }
                } else if anonymous_scalar
                    && !is_constant_decl
                    && let Some(tc) = type_constraint
                    && !crate::native_types::is_native_array_element_type(
                        &self.resolve_type_alias_constraint(tc),
                    )
                {
                    // A typed anonymous scalar (`my Int $`) used as a value: wrap
                    // it in a typed ContainerRef so the `of`-type constraint
                    // travels with the value (e.g. into a Pair value) and is
                    // enforced on assignment. Native types stay unwrapped (their
                    // raw value is needed for numeric ops).
                    self.code.emit(OpCode::Itemize);
                    let tc_idx = self.code.add_constant(Value::str(tc.clone()));
                    self.code.emit(OpCode::WrapTypedContainer {
                        type_idx: tc_idx,
                        default_of,
                    });
                }
            }
            Stmt::Expr(inner_expr) => {
                self.compile_expr(inner_expr);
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
                ..
            } if *mode == crate::ast::ForMode::Lazy => {
                self.compile_lazy_for_expr(
                    iterable,
                    param,
                    param_def.as_ref(),
                    params,
                    params_def,
                    *rw_block,
                    *explicit_zero_params,
                    body,
                    label,
                );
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
                self.compile_do_for_expr(
                    iterable,
                    param,
                    param_def.as_ref(),
                    params,
                    params_def,
                    *rw_block,
                    *explicit_zero_params,
                    body,
                    label,
                    *is_statement_modifier,
                    *mode,
                    *uses_block_magic,
                );
            }
            Stmt::While {
                cond,
                body,
                label,
                is_until,
                is_statement_modifier,
                ..
            } => {
                let modifier = *is_statement_modifier;
                self.compile_do_while_expr(cond, body, label, *is_until, modifier);
            }
            Stmt::Loop { .. } => self.compile_do_loop_expr(stmt),
            Stmt::ClassDecl { .. }
            | Stmt::RoleDecl { .. }
            | Stmt::SubsetDecl { .. }
            | Stmt::Package { .. } => {
                self.compile_type_decl_value(stmt);
            }
            Stmt::EnumDecl { .. } => {
                // Both the anonymous (`enum <a b c>`) and named (`enum Foo <a b c>`)
                // forms yield a Map in expression position; RegisterEnum pushes that
                // Map as the declaration's value.
                self.compile_stmt(stmt);
            }
            Stmt::Whenever { .. } => {
                // A `do whenever` expression gets its Tap directly from the
                // opcode, just like every other value-producing expression.
                let saved = self.do_stmt_yields_value;
                self.do_stmt_yields_value = true;
                self.compile_stmt(stmt);
                self.do_stmt_yields_value = saved;
            }
            // A `when`/`default` clause used as a TERM. A clause that MATCHES
            // never falls through to the next op: it raises `succeed` carrying
            // its own block value, which unwinds to the enclosing topicalizer.
            // Only the non-matching `when` continues, and it leaves the falsy
            // result of its own smartmatch test on the stack like any other
            // value-producing statement (ADR-0052), so nothing else is needed.
            Stmt::When { .. } | Stmt::Default(_) => {
                self.compile_stmt(stmt);
            }
            // `(while COND -> $x { ... })`: the lowering declares the parameter
            // around the loop. A written list has a `SetLine` in between.
            Stmt::Block(inner)
                if let [
                    decls @ ..,
                    run @ (Stmt::While { .. } | Stmt::Loop { repeat: true, .. }),
                ] = inner.as_slice()
                    && !decls.is_empty()
                    && decls.iter().all(|decl| matches!(decl, Stmt::VarDecl { .. })) =>
            {
                self.compile_do_pointy_while_expr(decls, run);
            }
            Stmt::Block(inner) => {
                // Not a `let`/`temp` save frame, measured against Rakudo. The
                // shape that reaches here is a contextualizer wrapping a
                // statement list -- string interpolation builds
                // `DoStmt(Stmt::Block(...))` -- and `temp`, which restores
                // unconditionally at the block that owns the save, does NOT
                // restore across one: `my $x = 1; my $s = "{ temp $x = 2; 'v' }"`
                // leaves `$x` at 2 in `raku`. A genuine value-position block
                // arrives as an `Expr::DoBlock` carrying
                // `DoBlockOrigin::SourceBlock` instead (GH-7635).
                self.compile_do_block_expr_scoped(inner, &None, crate::ast::DoBlockOrigin::Desugar);
            }
            // A term that hides an outer one gets its slot in the enclosing
            // scope, as a variable does (the first `BindGroup` arm below).
            Stmt::TermDeclGroup(inner) | Stmt::BindGroup(inner)
                if let [Stmt::VarDecl { name, marks, .. }] = inner.as_slice()
                    && marks.sigilless_decl
                    && self.shadows_outer_local(&crate::term_names::term_key(name)) =>
            {
                self.compile_stmt(stmt);
                self.compile_expr(&Expr::BareWord(name.clone()));
            }
            Stmt::TermDeclGroup(inner) => {
                self.compile_synthetic_block_inline(inner);
            }
            // A `my @x := LIST` / `my %h := ...` declaration used in expression
            // position (e.g. `+my @x := 1,2,3` or `plan +my @x := ...`); its
            // synthetic block carries a bound declaration. Like the other
            // declaration synthetic blocks above, compile it inline (NOT
            // scope-isolated) so the `my` declaration leaks into the enclosing
            // lexical scope — a `my` always declares in the current block
            // regardless of expression nesting. Scope-isolating it (the generic
            // arm below) would confine the binding to the synthetic block,
            // leaving the outer `@x` undeclared (read as Nil).
            // A name that hides an outer one gets a slot of its own here, in the
            // enclosing scope: inlined, it would live in the group's own scope,
            // and what follows would read the outer variable again.
            Stmt::BindGroup(inner)
                if let [Stmt::VarDecl { name, marks, .. }] = inner.as_slice()
                    && !marks.sigilless_decl
                    && !name.starts_with('&')
                    && self.shadows_outer_local(name) =>
            {
                self.compile_stmt(stmt);
                self.compile_expr(&crate::ast::temporize::variable_expr(name));
            }
            Stmt::BindGroup(inner) => {
                self.compile_synthetic_block_inline(inner);
            }
            // `(my $x += 1)`: the declaration is the enclosing scope's too, and
            // the value is the variable it declares, which the assignment
            // just wrote.
            Stmt::DeclCompoundGroup(_) => {
                self.compile_stmt(stmt);
                match crate::ast::decl_compound_assign::declared(stmt) {
                    Some(Stmt::VarDecl { name, .. }) => {
                        self.compile_expr(&crate::ast::temporize::variable_expr(name));
                    }
                    _ => {
                        self.code.emit(OpCode::LoadNil);
                    }
                }
            }
            // A scalar bind to a readonly RHS used in expression position
            // (`f(my $c := "lit")`): the synthetic block is
            // `[MarkReadonly(name), VarDecl{bind: Scalar}]`. As with the other
            // declaration synthetic blocks, the `my` must leak into the enclosing
            // scope. The block-final VarDecl helper does a plain assign (which a
            // preceding MarkReadonly would reject), so instead compile the
            // statements as ordinary statements (the statement-position path binds
            // correctly and leaks) and then push the bound variable as the
            // expression's value.
            Stmt::ReadonlyBindGroup(inner) => {
                let bound_name = inner.iter().find_map(|s| match s {
                    Stmt::VarDecl { name, .. } => Some(name.clone()),
                    _ => None,
                });
                for s in inner {
                    self.compile_stmt(s);
                }
                if let Some(name) = bound_name {
                    self.compile_expr(&Expr::Var(name));
                } else {
                    self.code.emit(OpCode::LoadNil);
                }
            }
            // A list/hash destructuring declaration used in expression position:
            // `if my ($a, $b) = f() { ... $a ... }`, `(my ($a, $b) = 1, 2)`. The
            // synthetic block starts with the tmp collector `VarDecl
            // {@__destructure_tmp__ = RHS}` followed by one `VarDecl` per target.
            // As with the other declaration synthetic blocks above, the `my`
            // targets must leak into the enclosing lexical scope (a `my` always
            // declares in the current block regardless of expression nesting), so
            // compile it inline rather than scope-isolated. Otherwise the targets
            // are confined to the synthetic block and read as undeclared in the
            // `if`/`while` body.
            // As the first `BindGroup` arm: a name that hides an outer one gets
            // its slot in the enclosing scope.
            Stmt::DestructureGroup(inner)
                if let Some((value, decls)) = inner.split_last()
                    && decls.iter().any(|decl| {
                        matches!(decl, Stmt::VarDecl { name, .. } if self.shadows_outer_local(name))
                    }) =>
            {
                for decl in decls {
                    self.compile_stmt(decl);
                }
                self.compile_tail_stmt_value(value);
            }
            Stmt::DestructureGroup(inner) => {
                self.compile_synthetic_block_inline(inner);
            }
            // An uninitialized grouped declaration (`my ($a, $b)`) is a List
            // expression whose elements are the newly declared scalar values.
            // It is scopeless: the declarations remain visible in the
            // surrounding lexical scope.
            stmt if let Some(inner) = crate::ast::signature_decl::declared_one_by_one(stmt) => {
                self.compile_declared_list(inner);
            }
            // The other sequences: the typed bind groups took their arms above.
            Stmt::SyntheticBlock(inner)
            | Stmt::WillGroup(inner)
            | Stmt::MethodAssignGroup(inner)
            | Stmt::LoopCondDeclGroup(inner)
            | Stmt::AttributeDeclGroup(inner)
            | Stmt::PackageHeaderGroup(inner) => {
                // `(my $x = $_ for LIST)`: the declaration is the enclosing
                // scope's, the value is the loop's
                // (`ast::modifier_decl_hoist::around_loop`).
                // So with what the condition of a loop declares
                // (`ast::loop_cond_decl`).
                if let [declarations @ .., run] = inner.as_slice()
                    && !declarations.is_empty()
                    && declarations
                        .iter()
                        .all(|decl| matches!(decl, Stmt::VarDecl { .. }))
                    && (matches!(
                        run,
                        Stmt::For { .. } | Stmt::While { .. } | Stmt::Given { .. }
                    ) || matches!(stmt, Stmt::LoopCondDeclGroup(_)))
                {
                    for declaration in declarations {
                        self.compile_stmt(declaration);
                    }
                    self.compile_expr_do_stmt(run);
                    return;
                }
                // Synthesized by a compile site, not written as braces, so it
                // opens no scope a save could resolve at.
                self.compile_do_block_expr_scoped(inner, &None, crate::ast::DoBlockOrigin::Desugar);
            }
            Stmt::Let { .. } | Stmt::TempMethodAssign { .. } => {
                self.compile_let_stmt_as_value(stmt);
            }
            // A bare call parsed as a statement still produces the value of the
            // call when it is embedded in an expression, such as a braced
            // interpolation inside a heredoc. Compiling it through the ordinary
            // statement path sinks the result and leaves Nil for the enclosing
            // string interpolation.
            Stmt::Call { name, args, .. } => {
                self.compile_tail_stmt_call_value(*name, args);
            }
            // `anon sub NAME ... {...}` (`SubScope::Anon`): build the routine
            // value carrying its declared name WITHOUT registering `&NAME` in
            // the enclosing scope.
            Stmt::SubDecl {
                scope: crate::ast::SubScope::Anon,
                ..
            } => {
                self.compile_anon_named_sub_decl(stmt);
            }
            // A `multi` declaration in expression position (`my $t := multi
            // foo(...) {...}`, `do multi sub ...`) registers the candidate and
            // evaluates to that CANDIDATE, not to the whole multi: a copy of
            // the declaration is built through the `anon sub NAME` path
            // (named, not registered, its traits not applied a second time)
            // and marked as a multi candidate, so it runs only this
            // candidate, answers `.multi`, and its `.dispatcher` is the multi
            // it joined. Like `.candidates`, it is a fresh value for the
            // candidate.
            Stmt::SubDecl {
                name,
                name_expr: None,
                multi: true,
                ..
            } if !name.resolve().is_empty() => {
                self.compile_stmt(stmt);
                let mut value = stmt.clone();
                if let Stmt::SubDecl {
                    scope,
                    custom_traits,
                    ..
                } = &mut value
                {
                    *scope = crate::ast::SubScope::Anon;
                    *custom_traits =
                        vec![(crate::ast::MULTI_CANDIDATE_VALUE_MARKER.to_string(), None)];
                }
                self.compile_anon_named_sub_decl(&value);
            }
            Stmt::SubDecl {
                name,
                name_expr: None,
                ..
            }
            | Stmt::MethodDecl {
                name,
                name_expr: None,
                ..
            }
            | Stmt::ProtoDecl {
                name,
                is_method: false,
                ..
            } if !name.resolve().is_empty() => {
                // A named sub/method declaration in expression position
                // (`my sub foo {...}`, `my method foo {...}`) registers the routine
                // and evaluates to the routine object itself (raku: a Sub / Method
                // value), so it can be stored or passed (e.g. to `.wrap`).
                self.compile_stmt(stmt);
                // Inside another routine the declaration is that routine's own
                // lexical: its value is the closure built here, not whatever a
                // by-name read finds -- a same-named sub of the enclosing
                // compunit (`sub EXPORT { ... sub to-json(...) {...} }` in a
                // module that also has a file-level `to-json`) shadows or
                // blocks the nested registration and was returned instead.
                if let Stmt::SubDecl {
                    scope: crate::ast::SubScope::My,
                    multi: false,
                    custom_traits,
                    ..
                } = stmt
                    && custom_traits.is_empty()
                    && self.lexically_in_routine
                {
                    let mut value = stmt.clone();
                    if let Stmt::SubDecl { scope, .. } = &mut value {
                        *scope = crate::ast::SubScope::Anon;
                    }
                    self.compile_anon_named_sub_decl(&value);
                    return;
                }
                let name_idx = self.code.add_constant(Value::str(name.resolve()));
                self.code.emit(OpCode::GetCodeVar(name_idx));
            }
            // `my $r = token a { a }` and `my $r = my token a { a }`: a class
            // takes the method `a`, a block the lexical `&a`, and the value is
            // a regex of its own that is not `=== &a` (#24688, #24695).
            Stmt::TokenDecl {
                name,
                body,
                param_defs,
                custom_traits,
                ..
            }
            | Stmt::RuleDecl {
                name,
                body,
                param_defs,
                custom_traits,
                ..
            } if custom_traits.is_empty() && declared_regex(body).is_some() => {
                self.compile_stmt(stmt);
                if let Some(regex) = declared_regex(body) {
                    let regex = regex.clone().with_name(*name);
                    let regex = regex.with_params(param_defs);
                    self.compile_expr(&Expr::Literal(crate::ast::Literal::regex_lit(regex)));
                }
            }
            // `my $r = my token a is t { a }`, a proto: the Regex that was
            // declared, with its traits, read back through its `&a` (#22962).
            Stmt::TokenDecl { name, .. } | Stmt::RuleDecl { name, .. }
                if !name.resolve().is_empty() =>
            {
                self.compile_stmt(stmt);
                let name_idx = self.code.add_constant(Value::str(name.resolve()));
                self.code.emit(OpCode::GetCodeVar(name_idx));
            }
            stmt if self.compile_tail_builtin_value(stmt) => {}
            Stmt::Label { .. } => {
                self.compile_stmts_value(std::slice::from_ref(stmt));
            }
            _ => {
                self.compile_stmt(stmt);
                self.code.emit(OpCode::LoadNil);
            }
        }
    }

    /// Compile CallOn expression: @($x), %($x), &code(args), value(args).
    pub(super) fn compile_expr_call_on(&mut self, target: &Expr, args: &[Expr]) {
        self.compile_expr_call_on_named(target, args, false);
    }

    /// [`Self::compile_expr_call_on`]; `by_name` says that `target` stands for
    /// the declared routine a call `name(...)` names, whose variable arguments
    /// are tagged with their containers as in any call by name.
    // Cost: O(size of the call).
    pub(super) fn compile_expr_call_on_named(
        &mut self,
        target: &Expr,
        args: &[Expr],
        by_name: bool,
    ) {
        // A call's invocant and arguments are value reads, never the target of
        // the enclosing `:=` bind. Reset scalar-bind autovivify so an
        // intermediate `%h<key>()...` invocant isn't promoted to a cell
        // (the bind leaf is the outermost index chain, compiled by the caller).
        let saved_bind_autoviv = self.scalar_bind_autovivify;
        self.scalar_bind_autovivify = false;
        self.compile_expr_call_on_inner(target, args, by_name);
        self.scalar_bind_autovivify = saved_bind_autoviv;
    }

    fn compile_expr_call_on_inner(&mut self, target: &Expr, args: &[Expr], by_name: bool) {
        // `&In::f(1)` for an `In` of the class body around is `In::f(1)`.
        if let Expr::CodeVar(name) = target
            && let Some(member) =
                self.class_body_symbol(name, super::class_body_types::Written::Code)
        {
            self.compile_expr_call_inner(&Symbol::intern(&member), args, false);
            return;
        }
        let own = match target {
            Expr::CodeVar(name) => self.my_code_var(name),
            _ => None,
        };
        let target = own.as_ref().unwrap_or(target);
        // `Foo(Any)` spelled as a call of the type object (a routine shares the
        // type's name, or an imported constant holds the type): the coercion
        // type, as `CallFunc` makes it.
        if (matches!(target, Expr::BareWord(_)) || self.names_a_type(target))
            && self.sole_arg_names_a_type(args)
        {
            self.compile_expr_call(
                &Symbol::intern("__mutsu_coercion_type"),
                &[target.clone(), args[0].clone()],
            );
            return;
        }
        // `Array[Int]()` is `Array[Int](Any)`.
        if args.iter().all(Self::is_callsite_line_marker)
            && matches!(target, Expr::Index { .. })
            && self.names_a_type(target)
        {
            self.compile_expr_call(
                &Symbol::intern("__mutsu_coercion_type"),
                &[target.clone(), Expr::BareWord("Any".to_string())],
            );
            return;
        }
        // @($x) -- array contextualizer: coerce single arg to Array
        if let Expr::ArrayVar(name) = target
            && (name == "__ANON_ARRAY__" || name.starts_with("__ANON_ARRAY_"))
            && args.len() == 1
        {
            self.compile_expr(&args[0]);
            let method_idx = self.code.add_constant(Value::str_from("Array"));
            self.code.emit(OpCode::CallMethod {
                name_idx: method_idx,
                arity: 0,
                modifier_idx: None,
                quoted: false,
                arg_sources_idx: None,
            });
            return;
        }
        // %(args) -- hash contextualizer or hash construction
        if let Expr::HashVar(name) = target
            && name == "__ANON_HASH__"
        {
            if args.len() == 1 {
                self.compile_expr(&args[0]);
                let method_idx = self.code.add_constant(Value::str_from("Hash"));
                self.code.emit(OpCode::CallMethod {
                    name_idx: method_idx,
                    arity: 0,
                    modifier_idx: None,
                    quoted: false,
                    arg_sources_idx: None,
                });
            } else {
                let n = args.len() as u32;
                for arg in args {
                    self.compile_expr(arg);
                }
                self.code.emit(OpCode::MakeHashFromPairs(n));
            }
            return;
        }
        // A bare block invoked with only syntactically container-less arguments
        // binds its implicit `$_` to a value with no container behind it, which
        // raku refuses to assign to (`{ $_ = 5 }(7)`). Decided here, from the
        // call site's own syntax, because the block is compiled elsewhere and
        // the same block is writable when called with an lvalue.
        // The sources the VM binds `is rw` parameters from describe what is
        // passed, i.e. the element of an assignment argument (see
        // `assign_arg_source`), not the assignment.
        let source_args: Vec<Expr> = args
            .iter()
            .map(|a| Self::assign_arg_source(a).unwrap_or_else(|| a.clone()))
            .collect();
        // A read-only scalar parameter (`sub f($x) { $b($x) }`) has no
        // container behind it either: the block's implicit `$_` is bound to
        // its immutable value, so writing `$_` dies as it does for a literal.
        let bare_args = !args.is_empty()
            && args.iter().all(|a| {
                Self::expr_yields_container_less_value(a) || self.is_readonly_param_operand(a)
            });
        if let Expr::CodeVar(name) = target
            && self.code_var_call_is_direct(name)
        {
            self.compile_expr(&Expr::Call {
                name: Symbol::intern(name),
                args: args.to_vec(),
                listop: false,
            });
            return;
        }
        if let Expr::CodeVar(name) = target {
            self.fold_lexical_sub_free_vars_for_code_var(name);
            // A block's own multi ranks a native argument as one; the call of
            // another code value keeps its sources plain, which the closure
            // kernels ask for.
            let notes = self.value_call_notes(&source_args, by_name);
            let arg_sources_idx = self.add_arg_sources(&source_args, notes);
            // ADR-0067's argument producer: `&g($c.v)` has no callee on the
            // stack, but the code variable's NAME is a compile-time constant,
            // so the VM resolves it exactly as `CallOnCodeVar` does.
            let name_sym = Symbol::intern(name);
            let amp = crate::symbol::amp_sym(name_sym);
            let name_idx = self.code.add_constant(Value::str(name.clone()));
            let code_var_callee = crate::opcode::RwArgCallee::CodeVar {
                name_idx,
                upvalue: None,
                local_slot: self.local_map.get(amp.as_str()).copied(),
            };
            let positional_indices = Self::arg_positional_indices(args);
            // A slip flattens once the arguments after it ran (#19135).
            let deferred_slips = Self::deferred_slips(args);
            self.expect_late_writes_in(args);
            for (i, arg) in args.iter().enumerate() {
                if self.compile_deferred_slip(&deferred_slips, i, arg) {
                    continue;
                }
                // `f($buf.list[0])` hands over the element's container.
                let cells =
                    self.core_list_cells(arg, super::list_item_cells::element_of_containers);
                let arg = Self::peel_variable_parens(cells.as_ref().unwrap_or(arg));
                // The parser's callsite-line marker (`c()`) is a constant
                // named Pair: load it whole instead of building it with
                // `MakeNamedArg` on every call (ADR-15737 D1).
                if let Some(marker) = Self::callsite_line_marker_const(arg) {
                    let idx = self.code.add_constant(marker);
                    self.code.emit(OpCode::LoadConst(idx));
                    continue;
                }
                // ADR-0021: `&code(args)` is a sub call, same call-site
                // named-ness rule as a regular function call. A
                // bareword-keyed fat-arrow/colonpair mints the named
                // flavour; everything else erases any named flavour the
                // argument value happens to carry.
                if matches!(arg, Expr::Binary { op, .. } if *op == crate::token_kind::TokenKind::FatArrow)
                {
                    self.mint_named_pair = true;
                }
                // `&g(@a[1] = v)`: bind the element's container when the callee
                // wants one, else pass the assignment's value (see
                // `compile_gated_assigned_arg`).
                if self.may_choose_container(arg)
                    && self.compile_choice_arg(
                        &code_var_callee,
                        positional_indices[i],
                        i as u32,
                        arg,
                        &Self::compile_call_on_arg_value,
                    )
                {
                    continue;
                }
                if Self::is_assigned_arg(arg, true) {
                    let callee = code_var_callee.clone();
                    self.compile_gated_assigned_arg(
                        arg,
                        callee.clone(),
                        positional_indices[i],
                        i as u32,
                        |s| s.compile_expr(arg),
                        |s, element| {
                            s.compile_expr(element);
                            s.maybe_promote_attr_arg_read(element);
                            s.mark_call_on_arg(callee, positional_indices[i], i as u32, element);
                        },
                    );
                } else if self.compile_nested_code_arg(
                    &code_var_callee,
                    positional_indices[i],
                    i as u32,
                    arg,
                ) {
                } else {
                    // An inline `my $x` argument (`&f(my $x)`, `&f :k(my $x)`)
                    // takes a real lexical slot, as in a plain sub call.
                    self.with_call_arg_decl_slot(arg, |s| s.compile_arg_expr(arg));
                    self.tag_scalar_arg_before_closure(args, i);
                    self.maybe_promote_attr_arg_read(arg);
                    self.mark_call_on_arg(
                        code_var_callee.clone(),
                        positional_indices[i],
                        i as u32,
                        arg,
                    );
                }
                if !Self::is_named_arg_expr(arg) {
                    self.code.emit(OpCode::ContainerizePair);
                }
                let names_container = match arg {
                    Expr::Var(_) => !self.is_readonly_param_operand(arg),
                    // A term too: untagged, its value alone would arrive.
                    Expr::BareWord(name) => {
                        self.names_sigilless_binding(name) && !self.reads_scalar_constant(arg)
                    }
                    _ => false,
                };
                if by_name
                    && names_container
                    && !matches!(self.code.ops.last(), Some(OpCode::WrapVarRef { .. }))
                    && let Some(name) = self.lvalue_root_key(
                        arg,
                        crate::ast::LvaluePeel::ASSIGN | crate::ast::LvaluePeel::SIGILLESS,
                    )
                {
                    self.emit_wrap_var_ref_arg_tag(&name);
                }
            }
            self.reread_late_written_args(None, args, &deferred_slips);
            self.emit_deferred_slip_args(&deferred_slips, args, |_| code_var_callee.clone());
            // A `&name` local in scope here is the callee's home, read through
            // ITS slot (see `OpCode::CallOnCodeVar::local_slot`).
            let local_slot = self.local_map.get(amp.as_str()).copied();
            self.note_unscoped_amp_read(name);
            self.note_lexsub_code_var(name);
            if let Some(chain_idx) = self.lexical_import_chain_idx(name_sym) {
                self.code.emit(OpCode::LexImportCall { chain_idx });
            }
            self.code.emit(OpCode::CallOnCodeVar {
                name_idx,
                arity: args.len() as u32,
                arg_sources_idx,
                bare_args,
                upvalue: None,
                local_slot,
                static_arg_types: crate::opcode::StaticArgTypes::NONE,
            });
            self.mark_bare_args_site(args);
        } else {
            // `{ f($x) }()`: the block runs in a frame of its own, as a stored
            // one does, so a variable it hands to a call is a shared cell.
            let literal = match target {
                Expr::Grouped(inner) => inner,
                _ => target,
            };
            let escaping = self.escaping_position || Self::is_closure_literal_arg(literal);
            self.with_escape(escaping, |c| c.compile_expr(target));
            // A method object (`$x.$m($i)`, `$m($x, $i)`) ranks a native
            // argument behind its invocant as one; any other call keeps its
            // sources plain, which the closure kernels ask for.
            // A literal beside a native variable, which names a source anyway,
            // is told as well: `$f($i, 1)` takes the `(int, int)` candidate.
            let may_pass_invocant = matches!(source_args.as_slice(), [first, _, ..]
                if !matches!(first, Expr::Literal(_)) && self.native_arg_type(first).is_none());
            let notes = self.value_call_notes(&source_args, may_pass_invocant);
            let arg_sources_idx = self.add_arg_sources(&source_args, notes);
            let positional_indices = Self::arg_positional_indices(args);
            let deferred_slips = Self::deferred_slips(args);
            self.expect_late_writes_in(args);
            for (i, arg) in args.iter().enumerate() {
                if self.compile_deferred_slip(&deferred_slips, i, arg) {
                    continue;
                }
                // `f($buf.list[0])` hands over the element's container.
                let cells =
                    self.core_list_cells(arg, super::list_item_cells::element_of_containers);
                let arg = cells.as_ref().unwrap_or(arg);
                if matches!(arg, Expr::Binary { op, .. } if *op == crate::token_kind::TokenKind::FatArrow)
                {
                    self.mint_named_pair = true;
                }
                // ADR-0067's argument producer: the callee code object is the
                // stack value `compile_expr(target)` just pushed, so the VM can
                // read its real signature — no name is needed anywhere.
                // `&g(@a[1] = v)`: bind the element's container when the callee
                // wants one, else pass the assignment's value (see
                // `compile_gated_assigned_arg`).
                if self.may_choose_container(arg)
                    && self.compile_choice_arg(
                        &crate::opcode::RwArgCallee::Code,
                        positional_indices[i],
                        i as u32,
                        arg,
                        &Self::compile_call_on_arg_value,
                    )
                {
                    continue;
                }
                if Self::is_assigned_arg(arg, true) {
                    let callee = crate::opcode::RwArgCallee::Code;
                    self.compile_gated_assigned_arg(
                        arg,
                        callee.clone(),
                        positional_indices[i],
                        i as u32,
                        |s| s.compile_expr(arg),
                        |s, element| {
                            s.compile_expr(element);
                            s.maybe_promote_attr_arg_read(element);
                            s.mark_call_on_arg(callee, positional_indices[i], i as u32, element);
                        },
                    );
                } else if self.compile_nested_code_arg(
                    &crate::opcode::RwArgCallee::Code,
                    positional_indices[i],
                    i as u32,
                    arg,
                ) {
                } else {
                    self.compile_arg_expr(arg);
                    self.tag_scalar_arg_before_closure(args, i);
                    self.maybe_promote_attr_arg_read(arg);
                    self.mark_call_on_arg(
                        crate::opcode::RwArgCallee::Code,
                        positional_indices[i],
                        i as u32,
                        arg,
                    );
                }
                if !Self::is_named_arg_expr(arg) {
                    self.code.emit(OpCode::ContainerizePair);
                }
            }
            self.reread_late_written_args(None, args, &deferred_slips);
            self.emit_deferred_slip_args(&deferred_slips, args, |_| {
                crate::opcode::RwArgCallee::Code
            });
            self.code.emit(OpCode::CallOnValue {
                arity: args.len() as u32,
                arg_sources_idx,
                bare_args,
            });
            self.mark_bare_args_site(args);
        }
    }

    /// Tag positional argument `args[i]` of a call made through a code
    /// variable / callable value (`&wrap($e, { ... $e ... })`) with
    /// `WrapVarRef` when it is a plain scalar local and a closure literal
    /// follows it in the argument list (#16179).
    ///
    /// A direct sub call tags every variable argument, and the tag boxes the
    /// variable's slot into its shared cell *before* the later closure
    /// argument is created, so the closure captures the cell: a callee that
    /// writes the argument (`is raw` / `is rw`, directly or through a `|c`
    /// forward) is then seen by the closure while the call runs. Without the
    /// tag the closure took a snapshot of the old value. Only this shape is
    /// tagged: blanket-tagging code-variable arguments changed the meaning of
    /// `&infix:<..>(..)` and bare-block calls.
    fn tag_scalar_arg_before_closure(&mut self, args: &[Expr], i: usize) {
        let arg = &args[i];
        if !matches!(arg, Expr::Var(_)) || !args[i + 1..].iter().any(Self::is_closure_literal_arg) {
            return;
        }
        let Some(name) = self.lvalue_root_key(arg, crate::ast::LvaluePeel::ASSIGN) else {
            return;
        };
        if self.local_map.contains_key(name.as_str()) {
            // The callee may write the argument (`is raw` / `is rw`, or a `|c`
            // forward of it): count it as mutated so the closure that follows
            // captures its shared cell, not a snapshot.
            self.note_atomic_env_sync_target(&name, true);
            self.emit_wrap_var_ref_arg_tag(&name);
        }
    }

    /// Compile Block expression -- inline if no placeholders, closure otherwise.
    pub(super) fn compile_expr_block(&mut self, stmts: &[Stmt]) {
        if Self::has_block_placeholders(stmts) {
            let placeholders = crate::ast::collect_placeholders_shallow(stmts);
            let compiled = self.compile_closure_body(&placeholders, &[], stmts);
            let esc = self.escaping_position;
            let cc_idx = self.add_closure_code_baked(compiled, esc);
            let idx = self.code.add_stmt(Stmt::Block(stmts.to_vec()));
            self.code.emit(OpCode::MakeBlockClosure(idx, Some(cc_idx)));
        } else {
            self.compile_block_inline(stmts);
        }
    }
}
