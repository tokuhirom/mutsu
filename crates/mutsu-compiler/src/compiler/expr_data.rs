use super::*;
use crate::compiler::helpers_dynamic::OuterStash;
use crate::opcode::SubscriptKind;

impl Compiler {
    /// A `$.attr` twigil naming a SCALAR attribute -- the only sigil whose
    /// public non-`rw` accessor hands back a bare value rather than a container,
    /// and therefore the only one whose read-modify-write raku sends to a
    /// throwaway itemization. Measured against raku v2026.07: `@.a`/`%.h` accept
    /// both `=` and `OP=` on a non-`rw` attribute, because assigning into a
    /// container is `STORE`. Mirrors
    /// `Interpreter::check_dot_twigil_accessor_writable`'s own sigil test.
    pub(super) fn is_dot_twigil_scalar(name: &str) -> bool {
        name.strip_prefix('.')
            .is_some_and(|attr| !attr.is_empty() && !attr.starts_with(['@', '%', '&']))
    }

    /// Whether `expr` is what `name mod= v` or `name [R-]= v` stores: the
    /// operator over the current value of `name`, which the parser marks.
    // Cost: O(1).
    fn is_operator_update(name: &str, expr: &Expr) -> bool {
        let (Expr::InfixFunc { left, .. } | Expr::MetaOp { left, .. }) = expr else {
            return false;
        };
        matches!(left.as_ref(), Expr::Unary {
            op: crate::token_kind::TokenKind::MetaAssignIdentity(_),
            expr: current,
                ..
        } if matches!(current.as_ref(), Expr::Var(read) if read == name))
    }

    /// Mark the next store to `name` as a `:=` rebind in expression context.
    ///
    /// A container rebind (`isa-ok (%qh := $t.new), $t`) replaces the whole
    /// container instead of assigning *into* the current value, which for a
    /// `%h` holding an immutable Set would wrongly throw "Cannot modify an
    /// immutable Set". A scalar rebind is a bind too: without its marker
    /// `SetLocal` treats it as a plain assignment, so `($p := IterationEnd)
    /// ...; $p =:= IterationEnd` would still see `$p` owning a Scalar.
    // Cost: O(1).
    fn emit_rebind_marks(&mut self, name: &str) {
        if name.starts_with(['@', '%']) {
            self.code.emit(OpCode::MarkBindContext);
        } else if !name.starts_with('&') {
            self.code.emit(OpCode::MarkScalarBindContext);
        }
        if name == "_" {
            self.note_topic_rebind();
        }
        // Signal rebind context for cleanup of old bind pairs / aliases.
        self.code
            .emit(OpCode::MarkRebindContext { topic: name == "_" });
    }

    /// The source of a `:=` rebind, compiled as an argument is, except that a
    /// pair (`$!p := k => 3`) is the value and not a named argument.
    // Cost: O(n), n = size of `expr`.
    pub(super) fn compile_bind_source(&mut self, expr: &Expr) {
        self.compile_call_arg(expr);
        if matches!(self.code.ops.last(), Some(OpCode::MakeNamedArg { .. })) {
            self.code.emit(OpCode::ContainerizePair);
        }
    }

    /// Compile AssignExpr: assignment as expression.
    pub(super) fn compile_expr_assign(&mut self, name: &str, expr: &Expr, is_bind: bool) {
        // Consume the `$.attr OP= v` marker the `Expr::CompoundAssign` arm set for
        // exactly this assignment. Taken (not read) so a nested assignment inside
        // the right-hand side compiles as an ordinary one.
        let dot_twigil_rmw = std::mem::take(&mut self.dot_twigil_rmw_assign)
            || Self::is_dot_twigil_scalar(name) && Self::is_operator_update(name, expr);
        let modifies = std::mem::take(&mut self.compound_assign_target);
        let value_only = std::mem::take(&mut self.assign_value_only);
        // Statement assignment has a dedicated marker too, because plain
        // `AssignExpr("self")` would rebind an ordinary object invocant.  The
        // VM accepts this marker only when the implicit invocant is a live
        // aggregate container supplied by the caller.
        if !is_bind && matches!(name, "self" | "\\self") && self.lexically_in_method {
            self.with_escape(true, |c| c.compile_expr(expr));
            let marker = self.code.add_constant(Value::str(
                crate::env::IMPLICIT_SELF_ASSIGN_NAME.to_string(),
            ));
            self.code.emit(OpCode::AssignExpr(marker, false));
            return;
        }
        // When `is_bind` is true, this is a `:=` rebind in expression context
        // (e.g., `if $_ := $c { }`). We compile it like `Stmt::Assign { op: Bind }`
        // so the old alias is broken and a new one is set up.
        if is_bind && self.compile_stash_var_bind(name, expr) {
            return;
        }
        if let Some(store) = super::pseudo_stash_store::dynamic_name_store(name, expr, is_bind) {
            self.compile_expr(&store);
            return;
        }
        if is_bind {
            let scalar_target = !name.starts_with(['@', '%', '&']);
            // As in the statement form: parentheses change nothing, and a
            // declaration runs before the markers its own store would consume,
            // to be bound as the variable it declares (#23236).
            let expr = if scalar_target {
                Self::container_behind_item(expr).unwrap_or_else(|| expr.peel_parens())
            } else {
                expr
            };
            let declared = Self::scalar_decl_bind_source(name, expr).map(|(decl, declared)| {
                self.compile_stmt(decl);
                Expr::Var(declared.to_string())
            });
            let expr = declared.as_ref().unwrap_or(expr);
            let defer_bind_marks = super::body_scans::expr_declares_bound_var(expr);
            if !defer_bind_marks {
                self.emit_rebind_marks(name);
            }
            if scalar_target
                && (matches!(expr, Expr::Index { .. })
                    || self.is_container_choice(expr)
                    || Self::is_bind_container_block(expr))
            {
                // `($x := @a[0])`: alias the element's own cell, exactly as the
                // statement form (`Stmt::Assign`'s `scalar_elem_bind`) does.
                let saved_av = self.scalar_bind_autovivify;
                let saved_terminal = self.bind_terminal;
                self.scalar_bind_autovivify = true;
                self.bind_terminal = true;
                self.bind_target_direct = true;
                let saved_raw = std::mem::replace(&mut self.raw_list_elem_terminal, true);
                self.compile_call_arg(expr);
                self.raw_list_elem_terminal = saved_raw;
                self.scalar_bind_autovivify = saved_av;
                self.bind_terminal = saved_terminal;
            } else {
                if crate::value::attr_twigil_base(name).is_some()
                    && let Expr::Var(src) = expr
                {
                    self.register_container_ref_capture_if_free(src);
                }
                self.bind_target_direct = scalar_target
                    && matches!(
                        expr,
                        Expr::MethodCall { .. } | Expr::DynamicMethodCall { .. }
                    );
                self.compile_bind_source(expr);
            }
            if defer_bind_marks {
                self.emit_rebind_marks(name);
            }
            self.emit_param_rebind_check(name);
            self.emit_code_var_check(name, expr, CodeVarStore::Bind);
            self.emit_set_named_var(name);
            // Leave the assigned value on the stack (expression context).
            if let Some(&slot) = self.local_map.get(name) {
                self.code.emit(OpCode::GetLocal(slot));
            } else {
                self.emit_variable_read_by_name(name);
            }
            // Tag for container-ref consumers.
            let source_slot = self.local_map.get(name).copied();
            let name_idx = self.variable_name_constant(name);
            self.code.note_rebound_slot(source_slot);
            if source_slot.is_none() {
                self.code.note_rebound_name(name);
            }
            self.code
                .emit(OpCode::TagContainerRef(name_idx, source_slot));
            return;
        }
        // $.attr = expr — In Raku, this assigns through self.attr's lvalue
        // result. Lower it to the same bytecode-backed helper used by an
        // explicit `$obj.attr = expr` so dynamically added rw accessors (for
        // example a Metamodel-generated Proxy accessor) are not mistaken for
        // a lexical `.attr` name and silently written nowhere.
        //
        // The same lowering serves `%.attr = ...` / `@.attr = ...`: a by-name
        // `AssignExpr("%.attr")` stores into whatever container env holds under
        // that name, which inside a method entered from another instance's
        // method is the CALLER's attribute — `%.d = Hash.new` in `$other.set`
        // emptied the calling object's own `%.d`.
        if !dot_twigil_rmw
            && let Some(attr_name) = name.strip_prefix('.').or_else(|| {
                name.strip_prefix(['@', '%'])
                    .and_then(|n| n.strip_prefix('.'))
            })
            && !attr_name.is_empty()
        {
            let value = match expr {
                Expr::Unary {
                    op: crate::token_kind::TokenKind::Pipe,
                    ..
                } => Expr::Grouped(Box::new(expr.clone())),
                _ => expr.clone(),
            };
            // Use the ordinary call producer so accessor-ref markers, closure
            // escape tracking, and argument-source metadata stay identical to
            // the parser-lowered `$obj.attr = value` form.  Emitting the five
            // stack operands by hand bypasses those call-site invariants and
            // lets the synthetic lvalue call disturb the enclosing method's
            // `self` slot when a dynamic accessor invokes a Proxy callback.
            self.compile_expr(&crate::lvalue_call::assign_method(
                // `self` is the immutable method invocant, not a caller
                // variable whose container should be passed to the helper.
                Expr::BareWord("self".to_string()),
                Expr::Literal(crate::ast::Literal::str(attr_name.to_string())),
                Vec::new(),
                value,
                crate::lvalue_call::AssignMethodHints {
                    dot_twigil: true,
                    ..Default::default()
                },
            ));
            return;
        }
        // A genuine assignment to a never-declared dynamic var (`$*x = ...` in
        // expression context) throws X::Dynamic::NotFound. The `:=` bind form
        // returns above; param binding / element auto-viv use other paths.
        self.maybe_emit_dynamic_var_check(name);
        if self.compile_call_result_store(name, expr) {
            return;
        }
        // Fuse `$x OP= rhs` (parsed as `$x = $x OP rhs`) into an atomic RMW for
        // plain env-named scalars; the fused op leaves the new value on the
        // stack, exactly what expression context wants.
        let bound = modifies && !is_bind && self.unit_writes.bound.contains(name);
        if !bound && self.try_compile_fused_compound_assign(name, expr, None) {
            self.emit_assigned_tag(name, value_only);
            return;
        }
        // The RHS value is stored into the target, so a closure literal here
        // escapes the creating frame exactly like the `Stmt::Assign` sibling
        // path (`compile_assignment_rhs_for_target`) already accounts for:
        // force a shared cell for the captured-and-mutated locals it closes
        // over. Missing this let `($cb = sub {...})` (an assignment used as
        // an expression, e.g. parenthesized or as an `if` condition) fall
        // back to a plain-value snapshot that a same-named parameter in
        // whatever frame later happens to call the closure could shadow
        // (#8663).
        if name.starts_with('\\') {
            self.compile_sigilless_assign_expr(name, expr);
            return;
        }
        self.with_escape(true, |c| c.compile_expr(expr));
        if let Some(coerce) = self.native_store_coercion(name, expr) {
            self.emit_native_coercion(coerce);
        }
        let stored = bound.then(|| self.emit_bound_aggregate_store(name));
        // A read-modify-write of a plain scalar checks its target after the
        // right-hand side, as the statement form does, so a name bound to an
        // immutable value is refused naming that value (#18986).
        if modifies && !is_bind && !name.starts_with(['@', '%', '&']) {
            let name_idx = self.code.add_constant(Value::str(name.to_string()));
            let check = self.read_only_check_op(name_idx, true);
            self.code.emit(check);
        }
        // An `@` target whose RHS is a `$` scalar variable itemizes, exactly as
        // the statement-position store does: `(@j = $c)` must be one element,
        // like `@j = $c` written as a statement.
        self.emit_array_target_itemize(name, expr);
        self.emit_code_var_check(name, expr, CodeVarStore::Assign);
        if let Some(&slot) = self.local_map.get(name) {
            self.code.emit(OpCode::AssignExprLocal(slot));
        } else if !is_bind
            && name.starts_with('&')
            && crate::qualified::is_qualified_str(&name[1..])
        {
            // `f(&Pkg::name = ...)` stores into the package stash exactly as
            // the statement `&Pkg::name = ...;` does, and yields the stored
            // value (#20580).
            let name_idx = self.variable_name_constant(name);
            self.code.emit(OpCode::CheckReadOnly(name_idx));
            self.emit_store_by_name(name_idx);
            self.emit_read_by_name(name_idx);
        } else {
            let name_idx = self.variable_name_constant(name);
            self.code.emit(OpCode::AssignExpr(name_idx, dot_twigil_rmw));
        }
        // Preserve lvalue container identity for expression-context consumers
        // (e.g. collected postfix `for` results).
        self.emit_assigned_tag(name, value_only);
        if let Some(stored) = stored {
            self.code.patch_jump(stored);
        }
    }

    /// `$t OP= v` with `v` on the stack, for a `$t` some `:=` names: when it
    /// is bound to an Array or a Hash, store into that and jump, leaving it as
    /// the value; answers the jump to patch.
    // Cost: O(1).
    fn emit_bound_aggregate_store(&mut self, name: &str) -> usize {
        let name_idx = self.variable_name_constant(name);
        let slot = self.local_map.get(name).copied().unwrap_or(u32::MAX);
        self.code
            .emit(OpCode::BoundAggregateStore { name_idx, slot });
        let to_plain = self.code.emit(OpCode::JumpIfFalse(0));
        let stored = self.code.emit(OpCode::Jump(0));
        self.code.patch_jump(to_plain);
        stored
    }

    /// `(t = EXPR)` for a sigilless `t`: the store the statement form makes,
    /// into whatever `t` is bound to (a variable, an array, the elements of a
    /// slice), then `t` as the value.
    // Cost: O(n), n = AST nodes of `expr`.
    fn compile_sigilless_assign_expr(&mut self, name: &str, expr: &Expr) {
        self.with_escape(true, |c| c.compile_expr(expr));
        let source_slot = self.local_map.get(name).copied();
        let name_idx = self
            .code
            .add_constant(Value::str(self.qualify_variable_name(name)));
        // A term bound to a plain value is readonly through its binding's
        // marker, which only `CheckReadOnly` consults (#17677). The store
        // into a term of an enclosing scope checks for itself.
        if !self.names_free_term(name) {
            self.code.emit(OpCode::CheckReadOnly(name_idx));
        }
        self.code.emit(OpCode::SigillessAggregateStore {
            name_idx,
            slot: source_slot.unwrap_or(u32::MAX),
        });
        if crate::term_names::term_spelling(name).is_some_and(|n| self.sigilless_locals.contains(n))
        {
            self.code.emit(OpCode::MarkParamRawBindContext);
        }
        self.emit_code_var_check(name, expr, CodeVarStore::Assign);
        self.emit_set_named_var(name);
        match source_slot {
            Some(slot) => self.code.emit(OpCode::GetLocal(slot)),
            None => self.emit_read_by_name(name_idx),
        };
        // Its container is that of `t`, for a consumer that writes to it.
        self.code
            .emit(OpCode::TagContainerRef(name_idx, source_slot));
    }

    /// The slot of the `$/` in scope when an outer block of this frame has one
    /// too (`method m($/) { for @<x> -> $/ { $<y> } }`): by name, the VM finds
    /// the outer one.
    // Cost: O(v), v = the locals of the frame ahead of the first `$/`.
    fn inner_match_var_slot(&self) -> Option<u32> {
        let slot = *self.local_map.get("/")?;
        let first = self.code.locals.iter().position(|name| name == "/")?;
        (first != slot as usize).then_some(slot)
    }

    /// Compile CaptureVar ($0, $1, etc.).
    pub(super) fn compile_expr_capture_var(&mut self, name: &str) {
        let slot = self.inner_match_var_slot();
        let keys: Vec<&str> = name.split_whitespace().collect();
        if keys.len() > 1 {
            // Multi-key subscript: $<w1 w2 w3> -> list of individual captures
            for key in &keys {
                let name_idx = self.code.add_constant(Value::str(format!("<{}>", key)));
                self.code.emit(OpCode::GetCaptureVar(name_idx, slot));
            }
            self.code.emit(OpCode::MakeArray(keys.len() as u32));
        } else {
            let name_idx = self.code.add_constant(Value::str(format!("<{}>", name)));
            self.code.emit(OpCode::GetCaptureVar(name_idx, slot));
        }
    }

    /// Compile Hash literal.
    pub(super) fn compile_expr_hash(&mut self, pairs: &[(String, Option<Expr>)]) {
        let n = pairs.len() as u32;
        let values: Vec<&Expr> = pairs
            .iter()
            .filter_map(|(_, value)| value.as_ref())
            .collect();
        // `{ a => $x, b => ($x = 2) }` reads `$x` once the entries ran.
        let whole = values.len() == pairs.len();
        let late = if whole {
            self.expect_late_writes(&values)
        } else {
            Vec::new()
        };
        for (key, val_opt) in pairs {
            // Push key as string constant
            let key_idx = self.code.add_constant(Value::str(key.clone()));
            self.code.emit(OpCode::LoadConst(key_idx));
            // Push value (or True if none, for bare colonpairs like :a). Values
            // are stored into the hash -> a closure value escapes the frame.
            if let Some(val_expr) = val_opt {
                self.with_escape(true, |c| c.compile_expr(val_expr));
                self.keep_slice_containers(val_expr);
            } else {
                self.code.emit(OpCode::LoadTrue);
            }
        }
        if whole {
            self.with_escape(true, |c| {
                c.reread_late_written_entries(&values, 2, |c, value, _| c.compile_expr(value));
            });
            self.emit_late_entry_values(&late, values.len(), 2);
        }
        self.code.emit(OpCode::MakeHash(n));
    }

    /// Compile Exists check (:exists).
    pub(super) fn compile_expr_exists(
        &mut self,
        target: &Expr,
        negated: bool,
        delete_adverb: crate::ast::DeleteAdverb,
        arg: &Option<Box<Expr>>,
        adverb: &crate::ast::ExistsAdverb,
    ) {
        use crate::ast::{DeleteAdverb, ExistsAdverb};
        let delete = delete_adverb == DeleteAdverb::On;
        if let Expr::Index {
            target: stash,
            index,
            is_positional: false,
            ..
        } = target
            && self.compile_dynamic_key_choice(stash, index, |entry| Expr::Exists {
                target: Box::new(entry),
                negated,
                delete: delete_adverb,
                arg: arg.clone(),
                adverb: *adverb,
            })
        {
            return;
        }
        let adverb_bits: u32 = match adverb {
            ExistsAdverb::None => 0,
            ExistsAdverb::Kv => 1,
            ExistsAdverb::NotKv => 2,
            ExistsAdverb::P => 3,
            ExistsAdverb::NotP => 4,
            ExistsAdverb::NotV => 5,
            ExistsAdverb::InvalidK => 6,
            ExistsAdverb::InvalidNotK => 7,
            ExistsAdverb::InvalidV => 8,
        };
        // Env variable special cases
        if !negated && arg.is_none() && *adverb == ExistsAdverb::None {
            match target {
                Expr::EnvIndex(key) => {
                    let key_idx = self.code.add_constant(Value::str(key.clone()));
                    self.code.emit(OpCode::ExistsEnvIndex(key_idx));
                    return;
                }
                Expr::Index {
                    target: t, index, ..
                } if matches!(t.as_ref(), Expr::HashVar(name) if name == "*ENV")
                    && matches!(index.as_ref(), Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Str(_))) =>
                {
                    if let Expr::Literal(lit) = index.as_ref()
                        && let crate::ast::LitView::Str(key) = lit.view()
                    {
                        let key_idx = self.code.add_constant(Value::str(key.to_string()));
                        self.code.emit(OpCode::ExistsEnvIndex(key_idx));
                        return;
                    }
                }
                _ => {}
            }
            // Non-index, non-env, non-multidim: use ExistsExpr
            if !matches!(
                target,
                Expr::Index { .. } | Expr::ZenSlice(_) | Expr::MultiDimIndex { .. }
            ) {
                self.compile_expr(target);
                self.code.emit(OpCode::ExistsExpr);
                return;
            }
        }
        // MultiDimIndex targets: compile as a call to
        // __mutsu_multidim_exists_adverb(target, negated, adverb, dim0, dim1, ...)
        if let Expr::MultiDimIndex {
            target: mdtarget,
            dimensions,
            is_positional,
        } = target
        {
            let adverb_str = match adverb {
                ExistsAdverb::Kv => "kv",
                ExistsAdverb::NotKv => "not-kv",
                ExistsAdverb::P => "p",
                ExistsAdverb::NotP => "not-p",
                ExistsAdverb::InvalidK => "k",
                ExistsAdverb::InvalidNotK => "not-k",
                ExistsAdverb::InvalidV => "v",
                ExistsAdverb::None => "none",
                ExistsAdverb::NotV => "not-v",
            };
            // Build args: target, negated_bool, adverb_name, dim0, dim1, ...
            let mut call_args = vec![
                mdtarget.as_ref().clone(),
                Expr::Literal(crate::ast::Literal::truth(negated)),
                Expr::Literal(crate::ast::Literal::str(adverb_str.to_string())),
            ];
            call_args.extend(dimensions.iter().cloned());
            if *is_positional {
                call_args.push(crate::ast::subscript_adverb::positional_marker());
            }
            let call = Expr::Call {
                name: crate::symbol::Symbol::intern("__mutsu_multidim_exists_adverb"),
                args: call_args,
                listop: false,
            };
            self.compile_expr(&call);
            return;
        }

        // The two halves of `%h<a>[0]:exists:delete` and `f()<k>:exists:delete`
        // go through one container, evaluated once.
        if delete
            && let Expr::Index {
                target: container,
                index,
                is_positional,
                ..
            } = target
            && self.written_container_name(container).is_none()
        {
            self.compile_through_bound_temp(container, index, *is_positional, |entry| {
                Expr::Exists {
                    target: Box::new(entry),
                    negated,
                    delete: delete_adverb,
                    arg: arg.clone(),
                    adverb: *adverb,
                }
            });
            return;
        }

        // Rich case: use ExistsIndexAdv opcode
        let is_zen = matches!(target, Expr::ZenSlice(_));
        let mut flags: u32 = 0;
        if negated {
            flags |= 1;
        }
        if arg.is_some() {
            flags |= 2;
        }
        if is_zen {
            flags |= 4;
        }
        flags |= adverb_bits << 4;
        if delete {
            flags |= crate::opcode::EXISTS_THEN_DELETE;
        } else if delete_adverb == DeleteAdverb::Off {
            flags |= crate::opcode::EXISTS_BESIDE_DELETE;
        }
        // The delete half reads the index the `:exists` half evaluated.
        let mut index_slot = None;
        // Record which bracket the subscript was written with, so the VM can
        // read `$c[0]` positionally and `$c{0}` as a key lookup on the same
        // Associative target instead of guessing from the index's type.
        if let Expr::Index { is_positional, .. } = target {
            flags |=
                crate::opcode::SubscriptKind::from_is_positional(*is_positional).to_flag_bits();
        }

        match target {
            Expr::ZenSlice(inner) => {
                self.compile_expr(inner);
            }
            Expr::Index {
                target: t, index, ..
            } => {
                self.compile_adverb_target(t);
                self.compile_expr(crate::ast::subscript_adverb::unslipped_index(index));
                self.complete_adverb_target(t);
                if delete && !matches!(index.as_ref(), Expr::Literal(_)) {
                    let name = format!("__mutsu_exists_idx_{}", self.code.locals.len());
                    let slot = self.alloc_fresh_local(&name);
                    self.code.emit(OpCode::Dup);
                    self.code.emit(OpCode::SetLocal(slot));
                    index_slot = Some(slot);
                }
            }
            _ => {
                self.compile_expr(target);
            }
        }
        if let Some(a) = arg {
            self.compile_expr(a);
        }
        // Emit the named variant when the target is an identifiable array
        // variable — this lets the VM consult the deleted-index tracker so
        // `@a[i]:delete:exists` reports the slot as missing even though
        // the slot still holds a type-object hole after deletion.
        let array_var_name = match target {
            Expr::Index { target: t, .. } => {
                self.postfix_index_name(t).filter(|n| n.starts_with('@'))
            }
            _ => None,
        };
        if let Expr::Index {
            index,
            is_positional,
            ..
        } = target
        {
            self.emit_lex_import_subscript(*is_positional);
            self.note_subscript_key(index, *is_positional);
        }
        if let Some(name) = array_var_name {
            let name_idx = self.variable_name_constant(&name);
            self.code
                .emit(OpCode::ExistsIndexNamedAdv { name_idx, flags });
        } else {
            self.code.emit(OpCode::ExistsIndexAdv(flags));
        }

        // The delete half of `:exists:delete` / `:delete:exists`. A zen slice
        // names every element, so it deletes the same set the whatever slice
        // `@a[*]:delete` does — the two only differ in how they were written.
        // (`@a[]:delete` alone never reaches here: the subscript parser rewrites
        // a zen slice carrying a *non*-`:exists` adverb into a Whatever index.)
        let whatever_index;
        let delete_parts = match target {
            Expr::Index {
                target: delete_target,
                index: delete_index,
                ..
            } => Some((delete_target.as_ref(), delete_index.as_ref())),
            Expr::ZenSlice(inner) => {
                whatever_index = Expr::Literal(crate::ast::Literal::WHATEVER);
                Some((inner.as_ref(), &whatever_index))
            }
            _ => None,
        };
        if delete && let Some((delete_target, delete_index)) = delete_parts {
            // A zen slice has no recorded bracket: the kind stays unknown.
            let delete_kind = match target {
                Expr::Index { is_positional, .. } => {
                    SubscriptKind::from_is_positional(*is_positional)
                }
                _ => SubscriptKind::Unknown,
            };
            let delete_positional = delete_kind == SubscriptKind::Positional;
            // `False`, or no answer at all: no element is there to remove, which
            // no immutable value refuses.
            let nothing_there = (flags & 3 == 0).then(|| {
                self.code.emit(OpCode::Dup);
                self.code.emit(OpCode::JumpIfFalse(0))
            });
            if let Some(var_name) = self.written_container_name(delete_target) {
                if Self::index_assign_target_requires_eval(delete_target) {
                    self.compile_expr(delete_target);
                    self.code.emit(OpCode::Pop);
                }
                match index_slot {
                    Some(slot) => {
                        self.code.emit(OpCode::GetLocal(slot));
                    }
                    None => self.compile_expr(delete_index),
                }
                let slot = self.delete_container_slot(&var_name);
                let name_idx = self.variable_name_constant(&var_name);
                self.emit_lex_import_subscript(delete_positional);
                self.note_subscript_key(delete_index, delete_positional);
                self.code
                    .emit(OpCode::DeleteIndexNamed(name_idx, slot, delete_kind));
            } else {
                self.compile_expr(delete_target);
                match index_slot {
                    Some(slot) => {
                        self.code.emit(OpCode::GetLocal(slot));
                    }
                    None => self.compile_expr(delete_index),
                }
                self.emit_lex_import_subscript(delete_positional);
                self.note_subscript_key(delete_index, delete_positional);
                self.code.emit(OpCode::DeleteIndexExpr(delete_kind));
            }
            // Keep the :exists result on the stack.
            self.code.emit(OpCode::Pop);
            if let Some(jump) = nothing_there {
                self.code.patch_jump(jump);
            }
        }
    }

    /// Compile PhaserExpr (BEGIN/INIT/CHECK/END as rvalue).
    pub(super) fn compile_expr_phaser(&mut self, kind: &PhaserKind, body: &[Stmt]) {
        match kind {
            crate::ast::PhaserKind::End => {
                // `my $x = END { ... }` carries no source-order index: an
                // rvalue phaser is not a statement the pre-registration pass
                // walks past, so it installs when execution reaches it.
                let end_stmt = Stmt::Phaser {
                    spans: Default::default(),
                    kind: crate::ast::PhaserKind::End,
                    body: body.to_vec(),
                    condition: None,
                    end_index: None,
                    bare: false,
                    scope: 0,
                };
                let idx = self.code.add_stmt(end_stmt);
                let site_id = super::compile_session::mint();
                self.code.emit(OpCode::PhaserEnd { idx, site_id });
                self.code.emit(OpCode::LoadNil);
            }
            // A BEGIN reaching the compiler is one the phaser lifter left in
            // place: the lifter hoists `BEGIN <expr>` to the unit's top level,
            // but it only walks the mainline, so every BEGIN inside a module's
            // routines arrives here. Compiled inline it would be re-evaluated on
            // every execution — `Digest::SHA2`'s per-round constant table was
            // rebuilt 64 times per compression block. Memoize it per site
            // instead: BEGIN promises one evaluation, and computing it at first
            // use (rather than hoisting it) keeps it after the declarations it
            // reads, e.g. a module-level `constant`.
            crate::ast::PhaserKind::Begin => {
                let site_id = self.begin_site_id(body);
                let idx = self.code.emit(OpCode::BeginOnceExpr {
                    body_end: 0,
                    site_id,
                });
                // As a `:=` source (`$x := BEGIN { ...; $q }`) the body's tail
                // hands out its container by itself.
                let is_bind_source = self.rw_tail_branch;
                self.compile_block_inline(body);
                if !is_bind_source {
                    self.emit_begin_tail_container(body);
                }
                self.code.patch_body_end(idx);
            }
            _ => self.compile_block_inline(body),
        }
    }

    /// The memo cell a `BEGIN <expr>` site claims at run time.
    ///
    /// It must be **stable across recompilations of the same source**: a block
    /// handed to a builtin that runs it through the AST carrier
    /// (`reduce`/`classify`/…) is recompiled on every call, so a counter handed
    /// out at compile time would mint a fresh cell each time and the BEGIN would
    /// run again. Hashing the source identity — declaring package, line, and the
    /// body itself — gives the same id every recompile. Two textually identical
    /// BEGINs on one line are told apart by an occurrence counter, so they keep
    /// separate cells within a compilation.
    pub(super) fn begin_site_id(&mut self, body: &[Stmt]) -> u64 {
        use std::hash::{Hash, Hasher};
        let mut hasher = std::hash::DefaultHasher::new();
        self.current_package.hash(&mut hasher);
        self.last_source_line.hash(&mut hasher);
        crate::ast::function_body_fingerprint(&[], &[], body).hash(&mut hasher);
        let base = hasher.finish();
        let seq = self.begin_site_seq.entry(base).or_insert(0);
        *seq += 1;
        let mut hasher = std::hash::DefaultHasher::new();
        base.hash(&mut hasher);
        seq.hash(&mut hasher);
        hasher.finish()
    }

    /// The memo cell an `augment class X { ... }` site claims at run time.
    ///
    /// Same recipe as [`Self::begin_site_id`] (declaring package, line, body
    /// fingerprint — stable across recompiles), plus the augmented class
    /// name so two augments of different classes on one line never collide.
    /// Real Raku elaborates `augment` at compile time of the enclosing code,
    /// once, however many times that code later runs; a `sub EXPORT` that
    /// re-augments the same class on every `use` (`Logic::Ternary`) must see
    /// the second and later calls as no-ops, not `X::Redeclaration`.
    pub(super) fn augment_site_id(&mut self, name: &str, body: &[Stmt]) -> u64 {
        use std::hash::{Hash, Hasher};
        let mut hasher = std::hash::DefaultHasher::new();
        "AugmentClass".hash(&mut hasher);
        name.hash(&mut hasher);
        self.current_package.hash(&mut hasher);
        self.last_source_line.hash(&mut hasher);
        crate::ast::function_body_fingerprint(&[], &[], body).hash(&mut hasher);
        let base = hasher.finish();
        let seq = self.augment_site_seq.entry(base).or_insert(0);
        *seq += 1;
        let mut hasher = std::hash::DefaultHasher::new();
        base.hash(&mut hasher);
        seq.hash(&mut hasher);
        hasher.finish()
    }

    /// Compile `once { ... }` expression.
    ///
    /// The once-site identity is the emitted `OnceExpr` op's bytecode position
    /// (used at run time as the cache key together with the enclosing routine
    /// clone id). Unlike the old global `STATE_COUNTER` key, the op position is
    /// deterministic across every recompilation of the same routine body — in
    /// particular, a worker thread that re-OTF-compiles the routine reaches the
    /// same `once` under the same key, which (with the shared `once_values`
    /// store) is what makes `once` fire once across threads.
    pub(super) fn compile_expr_once(&mut self, body: &[Stmt]) {
        let valued = super::sunk_tail::valued_loop(body);
        let body = valued.as_deref().unwrap_or(body);
        let once_idx = self.code.emit(OpCode::OnceExpr {
            body_end: 0,
            candidate: 0,
        });
        // The block's exit takes away what its declarations left by name.
        let scope = (!super::require_stubs::is_prefix_try_body(body)
            && (super::body_scans::declares_dynamic_local(body)
                || super::body_scans::declares_block_local(body)))
        .then(|| {
            self.code.emit(OpCode::BlockLocalScope {
                body_end: 0,
                succeed_boundary: false,
            })
        });
        // `temp` lasts until the end of the block, which has the variable.
        self.with_value_let_frame(body, |c| {
            c.with_succeed_barrier(body, true, |c| c.compile_block_inline(body))
        });
        if let Some(scope) = scope {
            self.code.patch_block_local_body_end(scope);
        }
        self.code.patch_body_end(once_idx);
    }

    /// The call of a visible `my &infix:<,>` that the comma list `elems` is.
    // Cost: O(1) unless a `&infix:<…>` lexical is in scope; then O(n), n = size
    // of the elements.
    pub(super) fn lexical_comma_call(&mut self, elems: &[Expr]) -> Option<Expr> {
        if elems.len() < 2 {
            return None;
        }
        let callee = self.lexical_infix_named(",")?;
        self.note_lexical_infix_call(&callee);
        Some(Expr::CallOn {
            target: Box::new(Expr::CodeVar(callee)),
            args: elems.to_vec(),
        })
    }

    /// The `once` sites compiled since op `from` are in a block inlined there,
    /// which is cloned at each entry: each keeps its value in a slot of the
    /// frame, which the entry clears, instead of the store of the routine's clone.
    // Cost: O(n), n = ops from `from` on; O(1) in a chunk without a `once`.
    pub(super) fn scope_once_sites(&mut self, from: usize) {
        if !self.code.has_once {
            return;
        }
        for ip in from..self.code.ops.len() {
            if let OpCode::OnceExpr { body_end, .. } = self.code.ops[ip] {
                let slot = self.alloc_local(&format!("__mutsu_once_{ip}"));
                self.code.ops[ip] = OpCode::BlockOnceExpr { body_end, slot };
            }
        }
    }

    /// Compile BracketArray expression ([...]).
    pub(super) fn compile_expr_bracket_array(&mut self, elems: &[Expr], trailing_comma: bool) {
        let call = self.lexical_comma_call(elems);
        let elems = call.as_ref().map_or(elems, std::slice::from_ref);
        let trailing_comma = trailing_comma && call.is_none();
        // Elements are stored into the array -> a closure element escapes.
        self.with_escape(true, |s| {
            let single_with_trailing_comma = trailing_comma && elems.len() == 1;
            if elems.len() == 1 && !single_with_trailing_comma {
                if let Expr::ArrayLiteral(items) = &elems[0] {
                    // A slip flattens once the elements after it ran (#19135).
                    let deferred_slips = Self::deferred_slips(items);
                    let late = s.expect_late_writes_in(items);
                    for (i, item) in items.iter().enumerate() {
                        if !s.compile_deferred_slip(&deferred_slips, i, item) {
                            s.compile_expr(item);
                        }
                    }
                    if deferred_slips.is_empty() {
                        let operands: Vec<&Expr> = items.iter().collect();
                        s.reread_late_written_operands(&operands, |s, item, _| {
                            s.compile_expr(item)
                        });
                        s.emit_late_values(&late, items.len());
                    }
                    s.emit_deferred_list_slips(&deferred_slips);
                    s.code.emit(OpCode::MakeRealArray(items.len() as u32));
                } else {
                    s.compile_expr(&elems[0]);
                    // When the single element is a scalar variable ($x) or explicit
                    // item context ($%h, $@a), use MakeRealArrayNoFlatten so that
                    // hash/array values held in scalars are not flattened.
                    // HashVar and ArrayVar (% and @ sigiled) SHOULD flatten.
                    let should_not_flatten = matches!(&elems[0], Expr::Var(_) | Expr::Itemize(_));
                    if let Expr::Var(name) = &elems[0]
                        && !name.starts_with('=')
                        && !Self::is_desugar_temp_name(name)
                    {
                        let name_idx = s.code.add_constant(Value::str(name.clone()));
                        let slot = s.local_map.get(name).copied();
                        s.code.emit(OpCode::MakeRealArrayOfVar { name_idx, slot });
                    } else if should_not_flatten {
                        s.code.emit(OpCode::MakeRealArrayNoFlatten(1));
                    } else {
                        s.code.emit(OpCode::MakeRealArray(1));
                    }
                }
            } else {
                let deferred_slips = Self::deferred_slips(elems);
                let late = s.expect_late_writes_in(elems);
                for (i, elem) in elems.iter().enumerate() {
                    if !s.compile_deferred_slip(&deferred_slips, i, elem) {
                        s.compile_expr(elem);
                    }
                }
                if deferred_slips.is_empty() {
                    let operands: Vec<&Expr> = elems.iter().collect();
                    s.reread_late_written_operands(&operands, |s, elem, _| s.compile_expr(elem));
                    s.emit_late_values(&late, elems.len());
                }
                s.emit_deferred_list_slips(&deferred_slips);
                if single_with_trailing_comma {
                    s.code
                        .emit(OpCode::MakeRealArrayNoFlatten(elems.len() as u32));
                } else {
                    s.code.emit(OpCode::MakeRealArray(elems.len() as u32));
                }
            }
        });
    }

    /// Compile Index expression (`target[index]` or `target{index}`).
    /// `may_name_type`: a bareword target may be a type to parameterize
    /// (`Array[Int]`, not `Array.[0]`).
    // Cost: O(n), n = nodes of the subscript.
    pub(super) fn compile_expr_index(
        &mut self,
        target: &Expr,
        index: &Expr,
        is_positional: bool,
        may_name_type: bool,
    ) {
        // Rewritten once here, not by re-entering: the rewrite of a rewrite
        // would drop the inlined levels twice.
        let rewritten_target;
        let target = match target {
            Expr::PseudoStash(stash) => match self.block_relative_caller_stash(stash) {
                Some(rewritten) => {
                    rewritten_target = Expr::PseudoStash(rewritten);
                    &rewritten_target
                }
                None => target,
            },
            _ => target,
        };
        if !is_positional
            && !self.scalar_bind_autovivify
            && (self.compile_dynamic_key_choice(target, index, |entry| entry)
                || self.compile_declared_lexical_entry(target, index)
                || self.compile_later_lexical_choice(target, index))
        {
            return;
        }
        // When in scalar bind context (`:=`), emit IndexAutovivifyLazy so that
        // binding alone doesn't autovivify (deferred until assignment).
        let use_autovivify = self.scalar_bind_autovivify;
        // A Block's subscript tail reads a plain variable receiver raw (see
        // `tail_raw_receiver`); only this subscript's own receiver does.
        let raw_receiver = std::mem::take(&mut self.tail_raw_receiver);
        let is_terminal = use_autovivify && self.bind_terminal;
        let cells = (is_terminal && is_positional)
            .then(|| self.core_list_cells(target, super::list_item_cells::containers_source))
            .flatten();
        let target = cells.as_ref().unwrap_or(target);
        let lazy_op = if is_terminal {
            OpCode::IndexAutovivifyLazyTerminal {
                is_positional,
                raw_list_elem: self.raw_list_elem_terminal,
            }
        } else {
            OpCode::IndexAutovivifyLazy { is_positional }
        };
        let saved_terminal = self.bind_terminal;
        self.bind_terminal = false; // inner `target` indices are intermediate
        let saved_raw_list_elem_terminal = self.raw_list_elem_terminal;
        self.raw_list_elem_terminal = false;

        // A `with`/`without` condition already owns the one evaluation of an
        // element's index. Reuse that evaluation's value and record the
        // source for the following topicalizing `given`; compiling the normal
        // target/index/read sequence here would run an effectful index twice.
        if let Some((container, positionals, observed)) = self.with_element_source_capture.take() {
            let mut path = Vec::new();
            let root = target.index_path(&mut path);
            path.push((index, is_positional));
            let root_name = crate::with_desugar::element_source_root_key(root);
            let path_matches = root_name.as_deref() == Some(container.as_str())
                && path
                    .iter()
                    .map(|(_, positional)| *positional)
                    .eq(positionals.iter().copied());
            if path_matches && path.len() > 1 {
                // The root variable is read like any other variable (so a
                // `gather` body sees its captured outer lexical), then the
                // indices in their normal left-to-right order; the path opcode
                // performs the chained read and records the path, under the
                // root's name, for writeback.
                self.compile_element_topic_root(root);
                for (path_index, _) in &path {
                    self.compile_subscript_index(path_index);
                }
                let container_idx = self.variable_name_constant(&container);
                self.code.emit(OpCode::TagElementSourcePath {
                    container_idx,
                    positionals,
                    observed,
                });
                self.bind_terminal = saved_terminal;
                self.raw_list_elem_terminal = saved_raw_list_elem_terminal;
                return;
            }
            if path_matches {
                self.compile_element_topic_root(root);
                self.compile_subscript_index(index);
                let container_idx = self.variable_name_constant(&container);
                self.code.emit(OpCode::TagElementSource {
                    container_idx,
                    positional: is_positional,
                    observed,
                });
                self.bind_terminal = saved_terminal;
                self.raw_list_elem_terminal = saved_raw_list_elem_terminal;
                return;
            }
            self.with_element_source_capture = Some((container, positionals, observed));
        }

        // Special case: CALLERS::<$*x> stash-subscript access — the "any caller
        // scope" twin below. It carries the twigil case (roast `CALLERS::<$*foo>`)
        // that the `$CALLERS::x` symbolic form cannot spell. Must precede the
        // CALLER:: check so "CALLERS::" is not mis-parsed as "CALLER::" + "S...".
        if let Expr::PseudoStash(stash) = target
            && let Some((rest, depth)) = Self::parse_callers_prefix(stash)
            && rest.is_empty()
            && let Expr::Literal(lit) = index
            && let crate::ast::LitView::Str(key) = lit.view()
        {
            // Only a scalar's binding is keyed without its sigil.
            let bare: String = match key.chars().next() {
                Some('@' | '%' | '&') => key.to_string(),
                Some('$') => key.chars().skip(1).collect(),
                // A sigil-less key names a term: a constant's binding is its
                // term key (#9962, #17846).
                _ => crate::term_names::term_key(key),
            };
            // Immediate-block `CALLERS::<$x>` is the lexical `OUTERS::` walk, the
            // stash twin of the `$CALLERS::x` routing in `emit_var_read`.
            if depth == 1 && self.in_immediate_block() {
                self.emit_block_callers_var_access(bare);
                self.bind_terminal = saved_terminal;
                self.raw_list_elem_terminal = saved_raw_list_elem_terminal;
                return;
            }
            let cascade = Self::callers_name_cascades(&bare);
            let name_idx = self.code.add_constant(Value::str(bare));
            self.code.emit(OpCode::GetCallersVar {
                name_idx,
                depth: depth as u32,
                cascade,
            });
            self.bind_terminal = saved_terminal;
            self.raw_list_elem_terminal = saved_raw_list_elem_terminal;
            return;
        }

        // Special case: CALLER::<$x> stash-subscript access resolves a caller-frame
        // lexical, exactly like the `$CALLER::x` symbolic form. Route both to the
        // same GetCallerVar opcode so the dynamic-ness check (X::Caller::NotDynamic)
        // and frame walk are shared. Supports nested CALLER::CALLER::<$x> too.
        if let Expr::PseudoStash(stash) = target
            && let Some((rest, depth)) = Self::parse_caller_prefix(stash)
            && rest.is_empty()
            && let Expr::Literal(lit) = index
            && let crate::ast::LitView::Str(key) = lit.view()
        {
            let bare: String = match key.chars().next() {
                Some('@' | '%' | '&') => key.to_string(),
                Some('$') => key.chars().skip(1).collect(),
                // A sigil-less key names a term (#9962, #17846).
                _ => crate::term_names::term_key(key),
            };
            // Immediate-block `CALLER::<$x>` resolves lexically, the stash twin of
            // the `$CALLER::x` routing in `emit_var_read`.
            if depth == 1 && self.in_immediate_block() {
                self.emit_caller_outer_var_access(bare, 1);
                self.bind_terminal = saved_terminal;
                self.raw_list_elem_terminal = saved_raw_list_elem_terminal;
                return;
            }
            let name_idx = self.code.add_constant(Value::str(bare));
            self.code.emit(OpCode::GetCallerVar {
                name_idx,
                depth: depth as u32,
            });
            self.bind_terminal = saved_terminal;
            self.raw_list_elem_terminal = saved_raw_list_elem_terminal;
            return;
        }

        // `CALLER::OUTER::<$x>` is `$CALLER::OUTER::x`.
        if let Expr::PseudoStash(stash) = target
            && self.compile_caller_scope_read(stash, index)
        {
            self.bind_terminal = saved_terminal;
            self.raw_list_elem_terminal = saved_raw_list_elem_terminal;
            return;
        }

        // Special case: CLIENT::<$x> is the lexical `CALLER::<$x>` of the nearest
        // caller living in another package, so the frame depth is only known at
        // run time: `GetCallerVar` with the `CLIENT_CALLER_DEPTH` sentinel.
        if let Expr::PseudoStash(stash) = target
            && stash == "CLIENT::"
            && let Expr::Literal(lit) = index
            && let crate::ast::LitView::Str(key) = lit.view()
        {
            let bare: String = match key.chars().next() {
                Some('$') => key.chars().skip(1).collect(),
                _ => key.to_string(),
            };
            let name_idx = self.code.add_constant(Value::str(bare));
            self.code.emit(OpCode::GetCallerVar {
                name_idx,
                depth: crate::opcode::CLIENT_CALLER_DEPTH,
            });
            self.bind_terminal = saved_terminal;
            self.raw_list_elem_terminal = saved_raw_list_elem_terminal;
            return;
        }

        // Special case: OUTER::<$x> / OUTERS::<$x> stash-subscript access resolves a
        // lexical of an enclosing scope, exactly like the `$OUTER::x` / `$OUTERS::x`
        // symbolic forms. Route both spellings to the same scope walk; without this
        // the stash form degrades to a flat-env hash scan, which silently cascades
        // through every outer scope (i.e. answers OUTER:: with OUTERS:: semantics)
        // and leaves OUTERS:: itself unresolved. Supports OUTER::OUTER::<$x> too.
        if let Expr::PseudoStash(stash) = target
            && let Some(scope) = Self::parse_outer_stash(stash)
            && let Expr::Literal(lit) = index
            && let crate::ast::LitView::Str(key) = lit.view()
            // A routine is no variable of the scope chain: the pad lists it.
            && (matches!(scope, OuterStash::Any)
                || !key.starts_with('&')
                || self.full_scope_chain().iter().any(|frame| frame.contains_key(key)))
        {
            // Only `$` is stripped: a scalar lives in `locals`/`env` under its bare
            // name, while `@a`/`%h`/`&f` keep their sigil in the key.
            let bare: String = match key.chars().next() {
                Some('$') => key.chars().skip(1).collect(),
                // A sigil-less key names a term: a constant's binding is its
                // term key (#9962) when one is declared in the scope chain.
                Some(c) if !matches!(c, '@' | '%' | '&') => {
                    let term = crate::term_names::term_key(key);
                    if self
                        .full_scope_chain()
                        .iter()
                        .any(|frame| frame.contains_key(term.as_str()))
                    {
                        term
                    } else {
                        key.to_string()
                    }
                }
                _ => key.to_string(),
            };
            match scope {
                OuterStash::At(depth) => self.emit_outer_var_access(bare, depth),
                // `OUTERS::` reaches the setting: a routine no enclosing scope
                // binds is CORE's (#17846).
                OuterStash::Any if bare.starts_with('&') => {
                    let key = bare.clone();
                    self.emit_outers_var_access(bare);
                    self.emit_core_routine_fallback(&key);
                }
                OuterStash::Any => self.emit_outers_var_access(bare),
                // Every unit has an `EXPORT` package in its pad, whether it
                // exports anything or not.
                OuterStash::Unit if bare == "EXPORT" => {
                    let package = self
                        .code
                        .add_constant(Value::package(crate::sym!("EXPORT")));
                    self.code.emit(OpCode::LoadConst(package));
                }
                OuterStash::Unit => self.emit_unit_var_access(bare),
            }
            self.bind_terminal = saved_terminal;
            self.raw_list_elem_terminal = saved_raw_list_elem_terminal;
            return;
        }

        // `LEXICAL::<$*k>`: a dynamic name in a lexical view searches the
        // dynamic scope, as `CALLER::<$*k>` and `OUTER::<$*k>` do, so it reads
        // what the plain `$*k` reads.
        if let Expr::PseudoStash(stash) = target
            && matches!(stash.as_str(), "LEXICAL::" | "::")
            && !use_autovivify
            && !is_positional
            && let Expr::Literal(lit) = index
            && let Some(key) = lit.as_str()
            && let Some(dynamic) = key.strip_prefix("$*")
            && dynamic.starts_with(|c: char| c.is_alphabetic() || c == '_')
            && !dynamic.contains("::")
        {
            self.compile_expr_var(&format!("*{dynamic}"));
            self.bind_terminal = saved_terminal;
            self.raw_list_elem_terminal = saved_raw_list_elem_terminal;
            return;
        }
        // `LEXICAL::<Int>`: the setting is the outermost lexical scope, which
        // the root stash reaches too.
        let root_stash = matches!((target, index), (Expr::PseudoStash(stash), Expr::Literal(lit))
            if stash == "LEXICAL::"
                && !use_autovivify
                && !is_positional
                && lit.as_str().is_some_and(crate::ast::core_named_type::is_core_type_name))
        .then(|| Expr::PseudoStash("::".to_string()));
        let target = root_stash.as_ref().unwrap_or(target);
        // `::<$x>`: a variable of any enclosing scope, as `LEXICAL::<$x>`.
        let lexical_stash =
            matches!((target, index), (Expr::PseudoStash(stash), Expr::Literal(lit))
            if stash == "::"
                && !use_autovivify
                && !is_positional
                && lit.as_str().is_some_and(|key| key.starts_with(['$', '@', '%', '&'])))
            .then(|| Expr::PseudoStash("LEXICAL::".to_string()));
        let target = lexical_stash.as_ref().unwrap_or(target);
        // `LEXICAL::<&name>`: every lexical visible here, the setting's
        // routines included, so a routine no enclosing scope binds is CORE's
        // (#17846).
        if let Expr::PseudoStash(stash) = target
            && stash == "LEXICAL::"
            && !use_autovivify
            && !is_positional
            && let Expr::Literal(lit) = index
            && let crate::ast::LitView::Str(key) = lit.view()
            && key.starts_with('&')
        {
            self.compile_expr(target);
            self.compile_subscript_index(index);
            self.code.emit(OpCode::Index {
                is_positional: false,
            });
            self.emit_core_routine_fallback(key);
            self.bind_terminal = saved_terminal;
            self.raw_list_elem_terminal = saved_raw_list_elem_terminal;
            return;
        }

        // `OUTER::<&f>` for a routine: the entry of the pad `OUTER::MY::` is.
        let routine_pad = match (target, index) {
            (Expr::PseudoStash(stash), Expr::Literal(lit))
                if matches!(Self::parse_outer_stash(stash), Some(OuterStash::At(_)))
                    && lit.as_str().is_some_and(|key| key.starts_with('&')) =>
            {
                Some(Expr::PseudoStash(format!("{stash}MY::")))
            }
            _ => None,
        };
        let target = routine_pad.as_ref().unwrap_or(target);

        // `MY::<$_>`: every scope has a topic, which the plain `$_` reads.
        if matches!(target, Expr::PseudoStash(stash) if matches!(stash.as_str(), "MY::" | "LEXICAL::"))
            && !is_positional
            && matches!(index, Expr::Literal(lit) if lit.as_str() == Some("$_"))
        {
            self.compile_expr_var("_");
            self.bind_terminal = saved_terminal;
            self.raw_list_elem_terminal = saved_raw_list_elem_terminal;
            return;
        }

        // `(::<$x>, ...)`: the element is the container of the variable, which
        // the plain `$x` in its place hands out.
        if let Expr::PseudoStash(stash) = target
            && matches!(stash.as_str(), "::" | "LEXICAL::")
            && use_autovivify
            && !is_positional
            && let Some(name) = super::pseudo_stash_store::qualified_name(stash, index)
            && !name.starts_with(['@', '%', '&'])
            && self
                .full_scope_chain()
                .iter()
                .any(|scope| scope.contains_key(&name))
        {
            self.compile_expr(&Expr::Var(name));
            self.bind_terminal = saved_terminal;
            self.raw_list_elem_terminal = saved_raw_list_elem_terminal;
            return;
        }

        // `MY::<$x>` before the scope's own `my $x`.
        if matches!(target, Expr::PseudoStash(stash) if matches!(stash.as_str(), "MY::" | "LEXICAL::"))
            && let Some(name) = super::pseudo_stash_store::qualified_name("MY::", index)
            && self.emit_later_decl_read(&name, 0)
        {
            self.bind_terminal = saved_terminal;
            self.raw_list_elem_terminal = saved_raw_list_elem_terminal;
            return;
        }

        // `MY::<$x>` in the body of a type, for a variable of that body: it
        // lives with the package, not in the pad.
        if matches!(target, Expr::PseudoStash(stash) if stash == "MY::")
            && !is_positional
            && let Some(name) = super::pseudo_stash_store::qualified_name("MY::", index)
            && !name.starts_with('&')
            && self
                .type_body_right_here()
                .is_some_and(|scope| scope.contains_key(&name))
        {
            self.compile_expr(&match name.split_at_checked(1) {
                Some(("@", rest)) => Expr::ArrayVar(rest.to_string()),
                Some(("%", rest)) => Expr::HashVar(rest.to_string()),
                _ => Expr::Var(name),
            });
            self.bind_terminal = saved_terminal;
            self.raw_list_elem_terminal = saved_raw_list_elem_terminal;
            return;
        }

        // `MY::<$x>` (and its `OUTER::`/`LEXICAL::` forms) with a literal key:
        // the pad description lists only that key's entry when the frame
        // declares it, so the read stops building every lexical in scope
        // (#9171). A key the pad does not declare keeps the whole stash.
        if let Expr::PseudoStash(stash) = target
            && Self::is_lexical_stash_name(stash)
            && self.block_relative_caller_stash(stash).is_none()
            && !use_autovivify
            && !is_positional
            && let Expr::Literal(lit) = index
            && let crate::ast::LitView::Str(key) = lit.view()
        {
            self.lexical_stash_key_filter = Some(key.to_string());
            self.compile_expr(target);
            self.lexical_stash_key_filter = None;
            self.compile_subscript_index(index);
            self.complete_adverb_target(target);
            self.code.emit(OpCode::Index {
                is_positional: false,
            });
            self.bind_terminal = saved_terminal;
            self.raw_list_elem_terminal = saved_raw_list_elem_terminal;
            return;
        }

        // Special case: %*ENV<key> compiles to GetEnvIndex
        if let Expr::HashVar(name) = target {
            if name == "*ENV" {
                // A place that takes the element's container
                // (`my $r := %*ENV<HOME>`) reads it as of any Hash.
                if !use_autovivify
                    && let Expr::Literal(lit) = index
                    && let crate::ast::LitView::Str(key) = lit.view()
                {
                    let key_idx = self.code.add_constant(Value::str_from(key));
                    self.code.emit(OpCode::GetEnvIndex(key_idx));
                } else {
                    self.compile_expr(target);
                    self.compile_subscript_index(index);
                    if use_autovivify {
                        self.emit_lex_import_subscript(is_positional);
                        self.note_subscript_key(index, is_positional);
                        self.code.emit(lazy_op);
                    } else {
                        self.emit_lex_import_subscript(is_positional);
                        self.note_subscript_key(index, is_positional);
                        self.code.emit(OpCode::Index { is_positional });
                    }
                }
            } else {
                // `%var{...}`: a candidate for `KeyUpvalue` once the variable
                // read turns out to be a captured one (ADR-18637 for hashes,
                // #19975), as `@var[...]` is below.
                let read_at = self.code.ops.len();
                self.compile_expr(target);
                let single_read = self.code.ops.len() == read_at + 1;
                self.compile_subscript_index(index);
                if use_autovivify {
                    self.emit_lex_import_subscript(is_positional);
                    self.note_subscript_key(index, is_positional);
                    self.code.emit(lazy_op);
                } else {
                    self.emit_lex_import_subscript(is_positional);
                    self.note_subscript_key(index, is_positional);
                    let index_at = self.code.ops.len();
                    self.code.emit(OpCode::Index { is_positional });
                    self.subscript_read = single_read.then_some((index_at, read_at));
                    if !is_positional && single_read {
                        self.code
                            .upvalue_index_candidates
                            .push((read_at as u32, index_at as u32));
                    }
                }
            }
        } else if let Expr::PseudoStash(stash) = target
            // A `CLIENT::` stash is a view of another frame, so even a bind's
            // read of it (`$p := CLIENT::LEXICAL::<$?PACKAGE>`) has no entry
            // to vivify. `DYNAMIC::` is one of the callers' frames.
            && (!use_autovivify || stash.starts_with("CLIENT::") || stash == "DYNAMIC::")
            && !is_positional
            && !Self::is_lexical_stash_name(stash)
            && self.class_body_stash_type(stash).is_none()
            // `OUTER::{$k}` reads the pad of that scope. That of an `EVAL` is
            // the caller's, which its env holds.
            && (self.in_eval_unit
                || !matches!(Self::parse_outer_stash(stash), Some(OuterStash::At(_))))
        {
            // `Pkg::<$x>` / `Pkg::{$k}`: fuse the stash with its subscript so an
            // ordinary package answers the one key instead of building its whole
            // stash (#9171). A slice or adverbed read never reaches here.
            self.compile_subscript_index(index);
            let name_idx = self.stash_name_constant(stash);
            self.code.emit(OpCode::GetPseudoStashKeyed(name_idx));
        } else {
            // `@var[...]`: a candidate for `IndexUpvalue` once the variable
            // read turns out to be a captured one (ADR-18637). The target is
            // one variable read with no control flow, so no jump can land
            // between the read and the `Index`.
            let read_at = self.code.ops.len();
            let fusable_target = is_positional
                && !use_autovivify
                && !raw_receiver
                && matches!(target, Expr::ArrayVar(_));
            if raw_receiver && matches!(target.peel_parens(), Expr::Index { .. }) {
                // `{ %h<a><b> }`: the element the outer subscript is taken of
                // is a container as well, or one still to be made.
                self.compile_return_rw_arg(target.peel_parens());
            } else if !((use_autovivify || raw_receiver) && self.emit_bind_chain_raw_target(target))
            {
                self.compile_expr(target);
                if is_terminal && saved_raw_list_elem_terminal {
                    self.emit_attribute_container_target(target);
                }
            }
            let single_read = self.code.ops.len() == read_at + 1;
            let target_kind = is_positional
                .then(|| self.subscript_target_kind(target, read_at))
                .flatten();
            self.compile_subscript_index(index);
            // `Array[Int]`: only the runtime knows whether the bareword is a
            // type, whose subscript parameterizes it (#19881, #23159). An
            // imported constant (NativeCall's `Pointer`) is bound as a term
            // here, but names what it holds; `my \T` does not.
            if is_positional && may_name_type && self.bareword_names_type(target) {
                // A parenthesized list or a scalar variable is one role type
                // argument.
                let grouped = matches!(index, Expr::Var(_))
                    || matches!(index, Expr::Grouped(inner) if matches!(**inner, Expr::ArrayLiteral(_)));
                let name_idx = match target {
                    Expr::BareWord(name) => {
                        Some(self.code.add_constant(Value::str(name.to_string())))
                    }
                    _ => None,
                };
                self.code
                    .emit(OpCode::TypeNameSubscript { grouped, name_idx });
            }
            if use_autovivify {
                self.emit_lex_import_subscript(is_positional);
                self.note_subscript_key(index, is_positional);
                self.code.emit(lazy_op);
            } else {
                self.emit_lex_import_subscript(is_positional);
                self.note_subscript_key(index, is_positional);
                let index_at = self.code.ops.len();
                self.code.emit(OpCode::Index { is_positional });
                self.subscript_read = single_read.then_some((index_at, read_at));
                if let Some(kind) = target_kind {
                    self.code.note_subscript_target(index_at, kind);
                }
                if fusable_target && single_read {
                    self.code
                        .upvalue_index_candidates
                        .push((read_at as u32, index_at as u32));
                }
            }
        }
        self.bind_terminal = saved_terminal;
        self.raw_list_elem_terminal = saved_raw_list_elem_terminal;
    }

    /// Whether `target` is a bareword only the runtime can tell from a type.
    // Cost: O(1) expected.
    pub(super) fn bareword_names_type(&self, target: &Expr) -> bool {
        let Expr::BareWord(name) = target else {
            return target.is_type_literal();
        };
        name != "self"
            && self
                .constant_value(name)
                .is_none_or(|v| v.package_symbol().is_some())
            && (self.names_imported_term(name)
                || self
                    .type_body_constant(name)
                    .is_some_and(|constant| constant.hides_term)
                || !self.sigilless_locals.contains(name)
                    && !self.enclosing_sigilless.contains(name))
    }

    /// Compile the *index* half of a subscript. The index selects which element
    /// the chain descends to; it is an ordinary value read and never part of the
    /// lvalue chain itself, so container mode must be off while compiling it.
    /// Without this, `c{@s[0]}` inside a bind / `return-rw` operand compiled
    /// `@s[0]` as a bind-ref too and passed a `ContainerRef` where the key was
    /// wanted.
    pub(super) fn compile_subscript_index(&mut self, index: &Expr) {
        let saved_av = self.scalar_bind_autovivify;
        let saved_terminal = self.bind_terminal;
        self.scalar_bind_autovivify = false;
        self.bind_terminal = false;
        let saved_raw_list_elem = self.raw_list_elem_terminal;
        self.raw_list_elem_terminal = false;

        match index {
            // A bare colon-pair/fat-arrow index (`R[:v<hi>]`) is a role
            // parameterization's NAMED type argument — Rakudo decides
            // named-ness from call-site SYNTAX, not from what flavour of
            // Pair the expression happens to evaluate to (ADR-0021), and a
            // subscript's bracket content is exactly a call's argument list
            // for this purpose. The generic `compile_expr` below (reached
            // for anything that isn't this shape) emits the data-default
            // `MakePair` (`ValuePair`), which `role_candidate_arity_ok`'s
            // named-argument scan cannot see — `role R[Str:D :$v]`'s only
            // candidate then looked like it took one POSITIONAL argument,
            // never matched, and `but R[:v<hi>]` died "No matching
            // candidate". Mint the named flavour here, the same way a
            // function call's argument-list compile does for `f(:v<hi>)`.
            Expr::Binary { op, .. } if *op == TokenKind::FatArrow => {
                self.mint_named_pair = true;
                self.compile_expr(index);
            }
            // A comma list of type arguments (`R[Int, :v<hi>]`) needs the
            // same per-element treatment. The generic `Expr::ArrayLiteral`
            // compile has no per-element "mint this one as named" hook, and
            // role type-arguments are pure values (never lvalue containers),
            // so a minimal element loop — mint the flag right before each
            // qualifying item, `compile_expr`, then the same `MakeArray` the
            // generic path ends with — is enough; the container-aliasing
            // machinery (`WrapVarRef`, rw-arg-callee marking) that path also
            // does is irrelevant here and deliberately skipped.
            Expr::ArrayLiteral(items)
                if items.iter().any(
                    |item| matches!(item, Expr::Binary { op, .. } if *op == TokenKind::FatArrow),
                ) =>
            {
                for item in items {
                    if matches!(item, Expr::Binary { op, .. } if *op == TokenKind::FatArrow) {
                        self.mint_named_pair = true;
                    }
                    self.compile_expr(item);
                }
                self.code.emit(OpCode::MakeArray(items.len() as u32));
            }
            _ => self.compile_expr(index),
        }
        self.note_fatal_slice_index(index);

        self.scalar_bind_autovivify = saved_av;
        self.bind_terminal = saved_terminal;
        self.raw_list_elem_terminal = saved_raw_list_elem;
    }

    /// The compiled receiver `target` of a subscript whose element is wanted as
    /// a container: ask for the attribute's own container when `target` reads
    /// one (`$!h<a b>`, `$obj.h<a>`), so that a write to the element creates the
    /// collection in an attribute that still holds `Any`.
    // Cost: O(1).
    pub(super) fn emit_attribute_container_target(&mut self, target: &Expr) {
        match target {
            Expr::Var(name) => {
                if let Some(attr) = Self::rw_tail_attribute_name(name) {
                    let idx = self.code.add_constant(Value::str(attr));
                    self.code.emit(OpCode::AttrContainerRef(idx));
                }
            }
            Expr::MethodCall { .. } if Self::is_accessor_shaped_arg(target) => {
                self.mark_trailing_method_call_as_accessor_ref();
            }
            _ => {}
        }
    }

    /// In a container-producing (bind / `return-rw`) subscript chain, read a
    /// plain variable target through its RAW slot.
    ///
    /// An ordinary `GetLocal` resolves a deferred `HashEntryRef` bind token to
    /// its current *value* (`Any` while the key does not exist), which severs
    /// the chain: `my $x := %h<a>; my $y := $x<b>` and the `is rw` lvalue-return
    /// twin `sub f(\c) is rw { return-rw c<b> }` called with a not-yet-existent
    /// `%h<a>` both then descend into `Any` instead of extending the deferred
    /// path. `GetLocalDeferred` hands the token itself to `IndexAutovivifyLazy`,
    /// whose `HashEntryRef` arm appends the next key so the eventual write
    /// autovivifies the whole path — the recursive descent a path-addressing
    /// routine performs.
    ///
    /// Only applies to a plain (twigil-free, unqualified) name that resolves to
    /// a local slot; anything else — a twigil'd or package-qualified variable,
    /// an env-based name, an expression — compiles normally, because those have
    /// their own read emitters in `compile_expr_var`. Returns whether it emitted
    /// the read.
    // ast-walkers: allow -- it emits code for one variable, looking through
    // the parentheses or the declaration around it
    pub(super) fn emit_bind_chain_raw_target(&mut self, target: &Expr) -> bool {
        // `($x)<a>`, `(@a[0])<a>`: the parentheses do not change the place.
        if let Expr::Grouped(inner) = target
            && matches!(inner.peel_parens(), Expr::Var(_) | Expr::Index { .. })
        {
            let inner = inner.peel_parens();
            if !self.emit_bind_chain_raw_target(inner) {
                self.compile_expr(inner);
            }
            return true;
        }
        // `(my $z := $x)<a>.push(1)`: declare the variable, then read its
        // container.
        if let Some(name) = Self::declared_scalar(target) {
            let variable = Expr::Var(name.to_string());
            self.compile_expr(target);
            self.code.emit(OpCode::Pop);
            return self.emit_bind_chain_raw_target(&variable) || {
                self.compile_expr(&variable);
                true
            };
        }
        // `$o.x<a>`: the container of an attribute that holds nothing yet.
        if let Expr::MethodCall {
            args,
            modifier: None,
            quoted: false,
            ..
        } = target
            && args.is_empty()
        {
            self.compile_expr(target);
            self.mark_trailing_method_call_as_accessor_ref();
            return true;
        }
        // A dynamic (`$*p := $*p<k>`): the deferred token lives in its slot when
        // this code declared it, else in env under the caller's binding (TOML's
        // table walk rebinds the caller's `$*tml` from a callee).
        if let Expr::Var(name) = target
            && name.len() > 1
            && name.starts_with('*')
            && !name[1..].starts_with('*')
            && !name.contains("::")
        {
            match self.local_map.get(name.as_str()).copied() {
                Some(slot) => self.code.emit(OpCode::GetLocalDeferred(slot)),
                None => {
                    let idx = self.variable_name_constant(name);
                    self.emit_deferred_read_by_name(idx)
                }
            };
            return true;
        }
        // `$!x<a>`: the container of an attribute that holds nothing yet.
        if let Expr::Var(name) = target
            && Self::rw_tail_attribute_name(name).is_some()
        {
            let read_at = self.code.ops.len();
            self.compile_expr(target);
            if self.code.ops.len() == read_at + 1 {
                match self.code.ops[read_at] {
                    OpCode::GetLocal(slot) => {
                        self.code.ops[read_at] = OpCode::GetLocalDeferred(slot);
                    }
                    _ => self.defer_read_by_name(read_at),
                }
            }
            return true;
        }
        // `$_[0]` is `$_` itself when it holds one item (#24232). A topic read
        // from a slot is one whose container nothing can observe.
        if matches!(target, Expr::Var(name) if name == "_") {
            self.compile_expr(target);
            if let Some(last) = self.code.ops.len().checked_sub(1) {
                self.defer_read_by_name(last);
            }
            return true;
        }
        let name = match target {
            Expr::Var(name) if Self::is_plain_lexical_name(name) => name.as_str(),
            // A bare word only *is* the variable under the same conditions the
            // ordinary `Expr::BareWord` compile requires (a sigilless binding or
            // an in-scope constant); anything else resolves as a type/package
            // through `GetBareWord` and must keep doing so.
            Expr::BareWord(name)
                if self.sigilless_locals.contains(name.as_str())
                    || self.constant_vars_in_scope.contains(name.as_str()) =>
            {
                name.as_str()
            }
            _ => return false,
        };
        // A `constant`'s compile-time value is read from the constant pool, not
        // from a slot — do not divert that.
        if self.constant_value(name).is_some() {
            return false;
        }
        // A sigil-less constant (#9962) or a sigilless binding (ADR-12441)
        // reads its term-namespace slot.
        let term_slot = matches!(target, Expr::BareWord(_))
            .then(|| {
                if self.sigilless_locals.contains(name) {
                    self.local_map
                        .get(crate::term_names::term_key(name).as_str())
                        .copied()
                } else {
                    self.term_constant_slot(name)
                }
            })
            .flatten();
        let storage = match term_slot {
            Some(_) => crate::term_names::term_key(name),
            None => name.to_string(),
        };
        let plain_slot = || {
            (!matches!(target, Expr::BareWord(_)) || !self.sigilless_locals.contains(name))
                .then(|| self.local_map.get(name).copied())
                .flatten()
        };
        match term_slot.or_else(plain_slot) {
            Some(slot) => {
                if self.compile_nested_index_bind_source {
                    let name_idx = self.variable_name_constant(&storage);
                    self.code.emit(OpCode::GetScalarContainer {
                        name_idx,
                        local_idx: Some(slot),
                    });
                } else {
                    self.code.emit(OpCode::GetLocalDeferred(slot));
                }
                true
            }
            // A scalar captured from an enclosing routine has no slot here; the
            // container is reached by name (the capture is a shared cell).
            None if self.compile_nested_index_bind_source && matches!(target, Expr::Var(_)) => {
                let name_idx = self.variable_name_constant(&storage);
                self.code.emit(OpCode::GetScalarContainer {
                    name_idx,
                    local_idx: None,
                });
                true
            }
            // The other consumers read a captured scalar by name, and need its
            // container only while it holds nothing yet (#23307).
            None if matches!(target, Expr::Var(_)) => {
                self.register_deferred_root_if_free(name);
                let name_idx = self.variable_name_constant(&storage);
                self.emit_deferred_read_by_name(name_idx);
                true
            }
            None => false,
        }
    }

    /// Compile StringInterpolation expression.
    pub(super) fn compile_expr_string_interpolation(&mut self, parts: &[Expr]) {
        let n = parts.len() as u32;
        let names: Vec<Option<Symbol>> = parts
            .iter()
            .map(|part| self.interpolation_part_name(part))
            .collect();
        for part in parts {
            match part {
                Expr::ArrayVar(name) => self.compile_expr(&Expr::Call {
                    name: crate::symbol::Symbol::intern("join"),
                    args: vec![
                        Expr::Literal(crate::ast::Literal::str(" ".to_string())),
                        Expr::ArrayVar(name.clone()),
                    ],
                    listop: false,
                }),
                Expr::HashVar(name) => self.compile_expr(&Expr::Unary {
                    op: crate::token_kind::TokenKind::Tilde,
                    expr: Box::new(Expr::HashVar(name.clone())),
                    word: false,
                }),
                Expr::DoStmt(stmt) if let Stmt::Block(body) = stmt.as_ref() => {
                    self.compile_interpolated_block(part, body);
                }
                Expr::CallOn { .. } | Expr::Call { .. } | Expr::LvalueCall { .. } => {
                    self.compile_expr(part);
                    self.code.emit(OpCode::DerefContainer);
                }
                _ => self.compile_expr(part),
            }
        }
        // The pieces fold through `~`'s candidates in scope, a block's own
        // or imported ones included (#18617). Ahead of the part names, which
        // are keyed by the `StringConcat`'s own ip.
        self.emit_lex_import_builtin_op(&OpCode::StringConcat(n));
        self.code.note_interp_part_names(names);
        self.code.emit(OpCode::StringConcat(n));
    }
}
