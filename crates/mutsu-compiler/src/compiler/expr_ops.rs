use super::*;
use crate::compiled_operator::MetaKind;
use crate::symbol::Symbol;

impl Compiler {
    /// Dispatch for operator-like expression forms.
    pub(super) fn compile_expr_op(&mut self, expr: &Expr) {
        match expr {
            Expr::Subst {
                pattern,
                replacement,
                samecase,
                sigspace,
                samemark,
                samespace,
                global,
                nth,
                x,
                start,
                replacement_thunk,
                tree,
            } => {
                self.compile_subst_replacement_thunk(
                    replacement_thunk.as_deref().map(|t| &t.expr),
                    tree.as_deref(),
                );
                self.compile_expr_subst(
                    pattern,
                    replacement,
                    *samecase,
                    *sigspace,
                    *samemark,
                    *samespace,
                    *global,
                    nth,
                    x,
                    start,
                    replacement_thunk.is_some(),
                );
            }
            Expr::NonDestructiveSubst {
                pattern,
                replacement,
                samecase,
                sigspace,
                samemark,
                samespace,
                global,
                nth,
                x,
                start,
                replacement_thunk,
                tree,
            } => {
                self.compile_subst_replacement_thunk(
                    replacement_thunk.as_deref().map(|t| &t.expr),
                    tree.as_deref(),
                );
                self.compile_expr_nondestructive_subst(
                    pattern,
                    replacement,
                    *samecase,
                    *sigspace,
                    *samemark,
                    *samespace,
                    *global,
                    nth,
                    x,
                    start,
                    replacement_thunk.is_some(),
                );
            }
            Expr::Transliterate {
                from,
                to,
                delete,
                complement,
                squash,
                non_destructive,
                adverbs: _,
            } => {
                self.compile_expr_transliterate(
                    from,
                    to,
                    *delete,
                    *complement,
                    *squash,
                    *non_destructive,
                );
            }
            Expr::HyperOp {
                op,
                left,
                right,
                dwim_left,
                dwim_right,
            } => {
                self.compile_expr_hyper_op(op, left, right, *dwim_left, *dwim_right);
            }
            Expr::HyperFuncOp {
                func_name,
                left,
                right,
                dwim_left,
                dwim_right,
            } => {
                // `@a >>[&infix:<+=>]>> 1` is `@a >>[+=]>> 1`.
                if let Some(op) = self
                    .derived_assign_operator(func_name)
                    .filter(|op| !op.starts_with('R'))
                {
                    let op = format!("{op}=");
                    self.compile_expr_hyper_op(&op, left, right, *dwim_left, *dwim_right);
                    return;
                }
                self.compile_expr_hyper_func_op(func_name, left, right, *dwim_left, *dwim_right);
            }
            Expr::MetaOp {
                meta,
                op,
                left,
                right,
            } => {
                // `1 S, 2` is the comma list: mutsu runs no infix in parallel,
                // so `S` has nothing to forbid.
                if let Some(items) = crate::rakuast::sequential_comma_operands(expr) {
                    let items = items.into_iter().cloned().collect();
                    self.compile_expr(&Expr::ArrayLiteral(items));
                    return;
                }
                self.compile_expr_meta_op(meta, op, left, right);
            }
            Expr::InfixFunc {
                name,
                left,
                right,
                modifier,
            } => {
                self.compile_expr_infix_func(name, left, right, modifier);
            }
            _ => unreachable!(),
        }
    }

    /// Compile s/// substitution.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn compile_expr_subst(
        &mut self,
        pattern: &str,
        replacement: &str,
        samecase: bool,
        sigspace: bool,
        samemark: bool,
        samespace: bool,
        global: bool,
        nth: &Option<Box<Expr>>,
        x: &Option<Box<Expr>>,
        start: &Option<Box<crate::ast::SubstStart>>,
        replacement_thunk: bool,
    ) {
        let subject = self.subst_subject.take();
        let pattern_idx = self.code.add_constant(Value::str(pattern.to_string()));
        let replacement_idx = self.code.add_constant(Value::str(replacement.to_string()));
        let (nth, x) = self.compile_subst_adverb_args(nth, x);
        let start = self.compile_subst_start(start);
        let qq_thunks = self.compile_pattern_qq_thunks(pattern);
        self.note_subst_subject(subject);
        self.code.emit(OpCode::Subst {
            pattern_idx,
            replacement_idx,
            samecase,
            sigspace,
            samemark,
            samespace,
            global,
            nth,
            x,
            start,
            replacement_thunk,
            qq_thunks,
        });
    }

    /// Push the values of a substitution's `:nth` and `:x` arguments, in that
    /// order, above the replacement thunk (`OpCode::Subst`'s stack layout),
    /// and report which of the two are present.
    // Cost: O(1) emitted ops plus the two argument expressions.
    fn compile_subst_adverb_args(
        &mut self,
        nth: &Option<Box<Expr>>,
        x: &Option<Box<Expr>>,
    ) -> (bool, bool) {
        for arg in [nth, x].into_iter().flatten() {
            self.compile_expr(arg);
        }
        (nth.is_some(), x.is_some())
    }

    /// Push a substitution's `:c` / `:pos` value above its `:x`'s, and report
    /// the `start` operand of `OpCode::Subst` (#18892).
    // Cost: O(1) emitted ops plus the argument expression.
    fn compile_subst_start(&mut self, start: &Option<Box<crate::ast::SubstStart>>) -> u8 {
        let Some(start) = start else {
            return 0;
        };
        self.compile_expr(&start.expr);
        if start.anchored { 2 } else { 1 }
    }

    /// Compile S/// non-destructive substitution.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn compile_expr_nondestructive_subst(
        &mut self,
        pattern: &str,
        replacement: &str,
        samecase: bool,
        sigspace: bool,
        samemark: bool,
        samespace: bool,
        global: bool,
        nth: &Option<Box<Expr>>,
        x: &Option<Box<Expr>>,
        start: &Option<Box<crate::ast::SubstStart>>,
        replacement_thunk: bool,
    ) {
        let subject = self.subst_subject.take();
        let pattern_idx = self.code.add_constant(Value::str(pattern.to_string()));
        let replacement_idx = self.code.add_constant(Value::str(replacement.to_string()));
        let (nth, x) = self.compile_subst_adverb_args(nth, x);
        let start = self.compile_subst_start(start);
        let qq_thunks = self.compile_pattern_qq_thunks(pattern);
        self.note_subst_subject(subject);
        self.code.emit(OpCode::NonDestructiveSubst {
            pattern_idx,
            replacement_idx,
            samecase,
            sigspace,
            samemark,
            samespace,
            global,
            nth,
            x,
            start,
            replacement_thunk,
            qq_thunks,
        });
    }

    /// Compile tr/// transliteration.
    pub(super) fn compile_expr_transliterate(
        &mut self,
        from: &str,
        to: &str,
        delete: bool,
        complement: bool,
        squash: bool,
        non_destructive: bool,
    ) {
        let from_idx = self.code.add_constant(Value::str(from.to_string()));
        let to_idx = self.code.add_constant(Value::str(to.to_string()));
        self.code.emit(OpCode::Transliterate {
            from_idx,
            to_idx,
            delete,
            complement,
            squash,
            non_destructive,
        });
    }

    /// Compile HyperOp (>>op<<).
    pub(super) fn compile_expr_hyper_op(
        &mut self,
        op: &str,
        left: &Expr,
        right: &Expr,
        dwim_left: bool,
        dwim_right: bool,
    ) {
        if !self.lexical_infix_ops.is_empty()
            && let Some(name) = self.lexical_infix_named(op)
        {
            self.note_lexical_infix_call(&name);
            self.compile_expr_hyper_func_op(&name, left, right, dwim_left, dwim_right);
            return;
        }
        // `@a »+=» 1` is `@a »[&infix:<+>]=» 1`.
        let routine = op
            .strip_suffix('=')
            .filter(|_| !self.lexical_infix_ops.is_empty())
            .and_then(|op| self.lexical_infix_named(op))
            .map(|name| {
                self.note_lexical_infix_call(&name);
                format!("[&{name}]=")
            });
        let op = routine.as_deref().unwrap_or(op);
        // The write-back below dispatches on the *shape* of the left operand, so
        // it must see the shape the source wrote, not the parenthesization
        // marker around it: `($a, $b) »~=» <x y>` is the same list of lvalues as
        // a bare one. Compiling a `Grouped` is transparent, so peeling here
        // changes nothing else.
        let left = left.peel_parens();
        // `»[+=]»` is `»+=»`: brackets around a hyper's infix only group it,
        // so the assignment test below must see the infix inside them.
        let op = op
            .strip_prefix('[')
            .and_then(|inner| inner.strip_suffix(']'))
            .filter(|inner| !inner.is_empty())
            .unwrap_or(op);
        // `(5, 6) »R-=« @a` is `@a »-=« (5, 6)`: a reversed assignment writes
        // its right operand.
        let (op, left, right, dwim_left, dwim_right) = match reversed_assign_op(op) {
            Some((op, true)) => (op, right.peel_parens(), left, dwim_right, dwim_left),
            Some((op, false)) => (op, left, right, dwim_left, dwim_right),
            None => (op, left, right, dwim_left, dwim_right),
        };
        // Detect assignment hyper-ops (e.g. >>+=>>, >>~=>>)
        // These need to compute with the base op and then assign back.
        // `»=»` is one of them: its base op IS `=`, which yields its right
        // operand, so the distributed list is what gets stored back.
        let is_assign_op = op == "="
            || (op.ends_with('=')
                && op.len() > 1
                && !matches!(
                    op,
                    "==" | "!=" | "<=" | ">=" | "===" | "!==" | "<=>" | "=~=" | "=:="
                ));
        // The base op of `»+=»` is `+`; the base op of `»=»` is `=` itself.
        // Only computed for an assignment hyper-op: slicing off a trailing byte
        // is safe there (every such op ends in the ASCII `=`), but not for an
        // arbitrary op, which may end in a multi-byte char (`»×»`).
        let base_op: &str = if !is_assign_op {
            op
        } else if op == "=" {
            "="
        } else {
            &op[..op.len() - 1]
        };
        if is_assign_op && !Self::is_named_assign_target(left) {
            self.compile_hyper_assign_through(base_op, left, right, dwim_left, dwim_right);
            return;
        }
        if is_assign_op {
            let merge_into_array = dwim_left && !dwim_right && matches!(left, Expr::ArrayVar(_));
            if merge_into_array {
                // `@a «=« (9, 8)`: the right operand sets the length, and the
                // assignment writes only the elements it reaches. The target's
                // current elements go first, then the hyper op's result, and the
                // store gets the two merged.
                self.compile_expr(left);
            }
            self.compile_expr(left);
            self.compile_expr(right);
            // A compound op (`«+=«`) over a longer right side cycles the array:
            // the merge re-applies the op to the already-updated slot, so it
            // needs the right operand again (kept in a temporary).
            let merge_right_tmp = (merge_into_array && base_op != "=").then(|| {
                let name = format!("__mutsu_tmp_hyper_rhs_{}", self.code.constants.len());
                let idx = self.code.add_constant(Value::str(name));
                self.code.emit(OpCode::Dup);
                self.emit_store_by_name(idx);
                idx
            });
            self.emit_lex_import_meta(Symbol::intern(base_op));
            if base_op != "=" {
                self.code.note_compound_op(self.code.ops.len());
            }
            self.emit_hyper_base_op(base_op, dwim_left, dwim_right);
            if merge_into_array && let Expr::ArrayVar(name) = left {
                // The expression's value is the hyper op's result (rakudo yields
                // `(9 8)` for `@a «=« (9, 8)`), the store gets it merged.
                let tmp_name = format!("__mutsu_tmp_hyper_assign_{}", self.code.constants.len());
                let tmp_idx = self.code.add_constant(Value::str(tmp_name));
                self.code.emit(OpCode::Dup);
                self.emit_store_by_name(tmp_idx);
                let name_idx = self
                    .code
                    .add_constant(Value::str("__mutsu_hyper_assign_merge".to_string()));
                let mut merge_arity = 2;
                if let Some(rhs_idx) = merge_right_tmp {
                    self.emit_read_by_name(rhs_idx);
                    let op_idx = self.code.add_constant(Value::str(base_op.to_string()));
                    self.code.emit(OpCode::LoadConst(op_idx));
                    merge_arity = 4;
                }
                self.code.emit(OpCode::CallFunc {
                    name_idx,
                    arity: merge_arity,
                    arg_sources_idx: None,
                    literal_native_args: 0,
                    static_arg_types: crate::opcode::StaticArgTypes::NONE,
                });
                self.emit_set_named_var(&format!("@{}", name));
                // The value is the slots as the assignment left them, cycled to
                // the result's length (rakudo: `@a «+=« (1, 2, 3)` over `[1, 2]`
                // yields `(5 4 5)`, the last slot twice).
                self.compile_expr(left);
                self.emit_read_by_name(tmp_idx);
                let view_idx = self
                    .code
                    .add_constant(Value::str("__mutsu_hyper_assign_view".to_string()));
                self.code.emit(OpCode::CallFunc {
                    name_idx: view_idx,
                    arity: 2,
                    arg_sources_idx: None,
                    literal_native_args: 0,
                    static_arg_types: crate::opcode::StaticArgTypes::NONE,
                });
                return;
            }
            // Assign the result back to the left-hand side variable. Keep a copy
            // on the stack (via Dup) so the hyper-assignment also yields its
            // value as an expression, e.g. `my @r = @a »+=« (1,2,3)`.
            match left {
                Expr::ArrayVar(name) => {
                    self.code.emit(OpCode::Dup);
                    self.emit_set_named_var(&format!("@{}", name));
                }
                Expr::HashVar(name) => {
                    self.code.emit(OpCode::Dup);
                    self.emit_set_named_var(&format!("%{}", name));
                }
                Expr::Var(name) => {
                    self.code.emit(OpCode::Dup);
                    self.emit_set_named_var(name);
                }
                // A slice of a named scalar or hash (`is_named_assign_target`).
                Expr::Index {
                    target,
                    index,
                    is_positional,
                    ..
                } => {
                    if let Some(name) = self.index_assign_target_name(target) {
                        let target_slot = self.local_map.get(&name).copied();
                        self.compile_expr(index);
                        let name_idx = self.variable_name_constant(&name);
                        self.emit_index_assign_named(
                            name_idx,
                            target_slot,
                            expr_index_assign_emit::IndexAssignFlags {
                                is_positional: *is_positional,
                                index_first: false,
                                concat_append: false,
                                element_share: false,
                            },
                            index,
                        );
                        self.code.mark_compound_store(self.code.ops.len() - 1);
                    }
                }
                // `compile_hyper_assign_through` took every other left side.
                _ => {}
            }
        } else {
            self.compile_expr(left);
            self.compile_expr(right);
            self.emit_lex_import_meta(Symbol::intern(op));
            self.code.emit(OpCode::HyperOp {
                op: Symbol::intern(op),
                dwim_left,
                dwim_right,
            });
        }
    }

    /// The operator under a hyper assignment: `»[&op]=»` calls the routine
    /// `&op`, which may be a parameter of this frame.
    // Cost: O(1).
    pub(super) fn emit_hyper_base_op(&mut self, base_op: &str, dwim_left: bool, dwim_right: bool) {
        let routine = base_op
            .strip_prefix('[')
            .and_then(|inner| inner.strip_suffix(']'))
            .unwrap_or(base_op);
        let op = if let Some(name) = routine.strip_prefix('&') {
            let inner = self.routine_operator_in_scope(routine);
            let name = inner.as_deref().map_or(name, |op| &op[1..]);
            OpCode::HyperFuncOp {
                name_idx: self.code.add_constant(Value::str(name.to_string())),
                dwim_left,
                dwim_right,
                writeback: false,
            }
        } else {
            OpCode::HyperOp {
                op: Symbol::intern(base_op),
                dwim_left,
                dwim_right,
            }
        };
        self.code.emit(op);
    }

    /// Compile HyperFuncOp (`>>[&func]<<`).
    pub(super) fn compile_expr_hyper_func_op(
        &mut self,
        func_name: &str,
        left: &Expr,
        right: &Expr,
        dwim_left: bool,
        dwim_right: bool,
    ) {
        self.compile_expr(left);
        self.compile_expr(right);
        let sigiled = format!("&{}", func_name.trim_start_matches('&'));
        let inner = self.routine_operator_in_scope(&sigiled);
        let func_name = inner.as_deref().unwrap_or(func_name);
        let name_idx = self.code.add_constant(Value::str(func_name.to_string()));
        // When the left operand is a simple lvalue (`$a`, `@a`), the hyper
        // function-op binds each element `rw`; a mutating code-ref (`&[+=]`,
        // a `sub (\a,\b) { a = ... }`) must write the result back into the
        // lvalue. Ask the VM to push the mutated left value, then store it,
        // unless nothing was mutated: a store of the same value is refused
        // where the name is bound to a List, as an `@` parameter can be.
        let writeback_target: Option<String> = match left {
            Expr::Var(name) => Some(name.clone()),
            Expr::ArrayVar(name) => Some(format!("@{}", name)),
            Expr::HashVar(name) => Some(format!("%{}", name)),
            _ => None,
        };
        self.code.emit(OpCode::HyperFuncOp {
            name_idx,
            dwim_left,
            dwim_right,
            writeback: writeback_target.is_some(),
        });
        if let Some(name) = writeback_target {
            let unchanged = self.code.emit(OpCode::JumpIfFalse(0));
            self.emit_set_named_var(&name);
            let end = self.code.emit(OpCode::Jump(0));
            self.code.patch_jump(unchanged);
            self.code.emit(OpCode::Pop);
            self.code.patch_jump(end);
        }
    }

    /// A literal list rewritten as a list of argument-less thunks, one per
    /// element — the operand shape a thunky base operator under `X`/`Z` needs,
    /// so it can re-evaluate a single element without re-running its siblings.
    ///
    /// `None` when the operand is not a list literal, which is exactly when
    /// Rakudo evaluates it once as an ordinary value.
    fn per_element_thunks(left: &Expr) -> Option<Expr> {
        let Expr::ArrayLiteral(elems) = left else {
            return None;
        };
        Some(Expr::ArrayLiteral(
            elems
                .iter()
                .map(|elem| Expr::AnonSub {
                    body: vec![Stmt::Expr(elem.clone())],
                    is_rw: false,
                    is_raw: false,
                    is_block: true,
                    doc: Default::default(),
                })
                .collect(),
        ))
    }

    /// Compile MetaOp (Rop, Xop, Zop).
    // ast-walkers: allow -- code generation: emits ops while it descends, it asks no question
    pub(super) fn compile_expr_meta_op(&mut self, meta: &str, op: &str, left: &Expr, right: &Expr) {
        let routine = matches!(meta, "R" | "X" | "Z")
            .then(|| self.lexical_meta_operator(op))
            .flatten();
        let op = routine.as_deref().unwrap_or(op);
        // Every branch below dispatches on the *shape* of an operand — a literal
        // list of lvalues, a grouped declaration, an `xx` to thunk per element —
        // so it must look through the parenthesization marker the parser records
        // for `(...)`. Compiling a `Grouped` is transparent, so peeling changes
        // nothing else. The marker still does its parse-time job of closing the
        // operand off from the argument-list lift; that happened before here.
        // `(a X b) X c` keeps its inner product as ONE operand (nested tuples)
        // where `a X b X c` is a single n-ary product (flat tuples): only the
        // operand as written, parenthesization included, can be chained.
        let written_left = left;
        let written_right = right;
        let left = left.peel_parens();
        let right = right.peel_parens();
        // The value of `@a[0] [&op]= v` is `@a[0] [&op] v`: a call of `&op`,
        // which may be a parameter that no name lookup at run time finds.
        if meta == "reduce"
            && let Some(name) = op.strip_prefix('&')
        {
            return self.compile_expr(&crate::rakuast::function_meta::assigned_value_of(
                &Expr::CodeVar(name.to_string()),
                left.clone(),
                right.clone(),
            ));
        }
        // `@a Z[&op] @b`: the calls of `&op` it stands for.
        if matches!(meta, "R" | "X" | "Z")
            && let Some(infix) = crate::rakuast::function_meta::routine_infix(op)
        {
            self.compile_routine_meta_op(meta, infix, written_left, written_right);
            return;
        }
        // A grouped declaration used as an X/Z operand (`my ($a, $b) Z ...`)
        // declares its scalars in the surrounding scope and contributes a List
        // of those scalar values. The declaration is a scopeless
        // `Stmt::GroupDecl`, so run the declarations first and continue with
        // the corresponding literal list operand.
        if matches!(meta, "X" | "Z")
            && let Expr::DoStmt(stmt) = left
            && let Some(stmts) = crate::ast::signature_decl::declared_one_by_one(stmt)
        {
            let mut targets = Vec::with_capacity(stmts.len());
            for stmt in stmts {
                let Stmt::VarDecl { name, .. } = stmt else {
                    // The expansion's source-form record emits nothing.
                    continue;
                };
                self.compile_stmt(stmt);
                targets.push(if let Some(name) = name.strip_prefix('@') {
                    Expr::ArrayVar(name.to_string())
                } else if let Some(name) = name.strip_prefix('%') {
                    Expr::HashVar(name.to_string())
                } else {
                    Expr::Var(name.clone())
                });
            }
            self.compile_expr_meta_op(meta, op, &Expr::ArrayLiteral(targets), right);
            return;
        }
        // `@b R»-=« @a` is `@a »-=« @b`.
        if meta == "R"
            && let Some((marks, inner)) = hyper_infix_parts(op)
            && crate::rakuast::function_meta::is_assignment_op(inner)
        {
            self.compile_expr_hyper_op(
                inner,
                right,
                left,
                marks[0].dwims_left(),
                marks[1].dwims_right(),
            );
            return;
        }
        if matches!(meta, "X" | "Z")
            && let Some(meta_kind) = MetaKind::lower(meta)
            && self.compile_meta_assign(meta_kind, op, left, right)
        {
            return;
        }
        // `X` / `Z` over a short-circuiting operator: a parenthesized literal
        // list is thunked per element, so an element runs only for the pairs
        // whose left element does not decide the result. Any other right
        // operand is evaluated once, which the ordinary MetaOp path does for
        // every operator but `andthen` (an undefined left element makes no
        // result) (#23352).
        if matches!(meta, "X" | "Z") {
            let thunks = match written_right {
                Expr::Grouped(_) => Self::per_element_thunks(right),
                _ => None,
            };
            let short_circuits = matches!(
                op,
                "and" | "&&" | "or" | "||" | "//" | "andthen" | "orelse" | "notandthen"
            );
            // The ones that answer `Empty` for a pair add nothing for it.
            let drops_pairs = matches!(op, "andthen" | "notandthen");
            if short_circuits && (thunks.is_some() || drops_pairs) {
                let thunked = thunks.is_some();
                let rewritten = Expr::Call {
                    name: Symbol::intern("__mutsu_metaop_shortcircuit"),
                    args: vec![
                        Expr::Literal(crate::ast::Literal::str(meta.to_string())),
                        Expr::Literal(crate::ast::Literal::str(op.to_string())),
                        left.clone(),
                        thunks.unwrap_or_else(|| right.clone()),
                        Expr::Literal(if thunked {
                            crate::ast::Literal::TRUE
                        } else {
                            crate::ast::Literal::FALSE
                        }),
                    ],
                    listop: false,
                };
                self.compile_expr(&rewritten);
                return;
            }
            let plain = match op {
                "and" => "&&",
                "or" => "||",
                "orelse" => "//",
                _ => op,
            };
            if plain != op {
                self.compile_expr_meta_op(meta, plain, written_left, written_right);
                return;
            }
        }
        // `Xxx` / `Zxx` over a literal list: `xx` re-evaluates its left operand
        // once per repetition, and under a cross/zip that re-evaluation is
        // *per element* — `($i++, 100) Xxx 3` is `(0,1,2), (100,100,100)`, not
        // three copies of the whole list. So each element gets its own thunk and
        // the carrier repeats one element at a time. A left side that is not a
        // list literal (`$i++ Xxx 3`, `@a Xxx 3`, `(...).list Xxx 3`) is a single
        // already-evaluated value in Rakudo too, and falls through to the
        // ordinary MetaOp path.
        if matches!(meta, "X" | "Z")
            && op == "xx"
            && let Some(thunks) = Self::per_element_thunks(left)
        {
            let carrier = if meta == "X" {
                "__mutsu_cross_xx"
            } else {
                "__mutsu_zip_xx"
            };
            let rewritten = Expr::Call {
                name: Symbol::intern(carrier),
                args: vec![right.clone(), thunks],
                listop: false,
            };
            self.compile_expr(&rewritten);
            return;
        }
        if meta == "R" {
            // R-meta can stack (RRop, RRRop, ...). Normalize to base operator and parity.
            let mut base = op;
            let mut reverse_count = 1usize;
            while let Some(rest) = base.strip_prefix('R') {
                reverse_count += 1;
                base = rest;
            }
            let reversed = reverse_count % 2 == 1;
            let (eval_left, eval_right) = if reversed {
                (right, left)
            } else {
                (left, right)
            };

            if base == "andthen" && reversed && !Self::andthen_rhs_is_code_literal(eval_right) {
                let thunked = Expr::AnonSub {
                    body: vec![Stmt::Expr(eval_right.clone())],
                    is_rw: false,
                    is_raw: false,
                    is_block: true,
                    doc: Default::default(),
                };
                let rewritten = Expr::Call {
                    name: Symbol::intern("__mutsu_reverse_andthen"),
                    args: vec![eval_left.clone(), thunked],
                    listop: false,
                };
                self.compile_expr(&rewritten);
                return;
            }

            let logical_token = match base {
                "and" | "&&" => Some(TokenKind::AndAnd),
                "or" | "||" => Some(TokenKind::OrOr),
                "//" | "orelse" => Some(TokenKind::OrElse),
                "andthen" => Some(TokenKind::AndThen),
                "notandthen" => Some(TokenKind::NotAndThen),
                _ => None,
            };
            if let Some(op_tok) = logical_token {
                let rewritten = Expr::Binary {
                    left: Box::new(eval_left.clone()),
                    op: op_tok,
                    right: Box::new(eval_right.clone()),
                    form: Default::default(),
                };
                self.compile_expr(&rewritten);
                return;
            }

            // `but` and `does` are mixins, compiled from the operands' source;
            // `xx` makes a thunk of the operand it repeats.
            if matches!(base, "but" | "does" | "xx") {
                let rewritten = Expr::Binary {
                    left: Box::new(eval_left.clone()),
                    op: TokenKind::Ident(base.to_string()),
                    right: Box::new(eval_right.clone()),
                    form: Default::default(),
                };
                self.compile_expr(&rewritten);
                return;
            }
        }
        // Every path from here on emits a `MetaOp*` opcode, whose meta-operator
        // is typed (`crate::compiled_operator::MetaKind`) instead of a pooled
        // string the VM re-matches per execution. The parser spells only
        // `R`/`X`/`Z`, and `build_meta_assign_expr` only `reduce`, so an
        // unrecognized spelling is unreachable; it keeps the diagnostic the VM
        // used to raise from its `_` arm rather than silently compiling to
        // something else.
        let Some(meta_kind) = MetaKind::lower(meta) else {
            let msg_idx = self
                .code
                .add_constant(Value::str(format!("Unknown meta operator: {}", meta)));
            self.code.emit(OpCode::LoadConst(msg_idx));
            self.code.emit(OpCode::Die {
                user_throw: false,
                list_arg: false,
            });
            return;
        };
        // `a RX= b` is `b X= a`: the assignment under the cross, with both its
        // sides swapped back.
        if meta == "R" && matches!(op, "X=" | "Z=") {
            let list = &op[..1];
            return self.compile_expr(&Expr::MetaOp {
                meta: list.to_string(),
                op: "RR=".to_string(),
                left: Box::new(right.clone()),
                right: Box::new(left.clone()),
            });
        }
        // List-associative chaining for X/Z: `a X b X c` is a single n-ary
        // cross/zip producing flat n-tuples, not left-nested pairs. Collect a
        // chain of identical (meta, op) MetaOps into one flat operand list and
        // emit a single n-ary op. Only the plain general op reaches here; the
        // special short-circuit ops above return early, so they never chain.
        // `=:=`/`!=:=` compare container identity, so an operand list of scalar
        // variables (`($a,$b) X=:= ($c,$d)`) must preserve each element's
        // container (raku Lists retain element containers). Compile such
        // operands ref-preserving so the runtime sees `ContainerRef`s.
        let is_identity_op = op == "=:=" || op == "!=:=";
        // `a R| b R| c` is one call of `|` with the operands reversed, and
        // `a RZ b RZ c` one zip.
        let reversed_list = meta == "R" && Self::is_reversible_list_op(op);
        if meta == "X" || meta == "Z" || reversed_list {
            // `a X b X c` is `MetaOp(X, MetaOp(X, a, b), c)`: one operand list.
            let mut operands = written_left.flatten_meta_chain(meta, op);
            operands.push(right);
            // A junction operator takes a junction operand as it is, which the
            // two-operand reversal would thread over.
            let junction = reversed_list && matches!(op, "|" | "&" | "^");
            if operands.len() > 2 || junction {
                for operand in &operands {
                    if is_identity_op {
                        self.compile_meta_identity_operand(operand);
                    } else {
                        self.compile_list_infix_operand(meta_kind, op, operand);
                    }
                }
                if !is_identity_op {
                    self.reread_late_written_operands(&operands, |c, operand, _| {
                        c.compile_list_infix_operand(meta_kind, op, operand)
                    });
                }
                self.emit_lex_import_builtin_meta(op);
                if op.is_empty() {
                    self.emit_lex_import_list_infix(meta);
                }
                self.code.emit(OpCode::MetaOpNary {
                    meta: meta_kind,
                    op: Symbol::intern(op),
                    count: operands.len() as u32,
                });
                return;
            }
        }
        if is_identity_op && (meta == "X" || meta == "Z") {
            self.compile_meta_identity_operand(left);
            self.compile_meta_identity_operand(right);
        } else {
            self.compile_list_infix_operand(meta_kind, op, left);
            self.compile_list_infix_operand(meta_kind, op, right);
            self.reread_late_written_left(left, right);
        }
        self.emit_lex_import_builtin_meta(op.trim_start_matches('R'));
        if op.is_empty() && matches!(meta, "X" | "Z") {
            self.emit_lex_import_list_infix(meta);
        }
        self.code.emit(OpCode::MetaOp {
            meta: meta_kind,
            op: Symbol::intern(op),
        });
    }

    /// Whether `expr` reads one element: `@a[0]`, `%h<a>`, and not a slice.
    // Cost: O(1).
    fn is_one_element(expr: &Expr) -> bool {
        matches!(expr, Expr::Index { index, .. }
            if !Self::for_index_is_slice(index) && !matches!(**index, Expr::ArrayVar(_)))
    }

    /// Compile an operand of a meta-operator. For `Z`, a `$` variable is one
    /// item whatever it holds; a Set, a Bag and a Mix have no itemized form of
    /// their own, so the `@a = $x` opcode marks them.
    ///
    /// The rows of plain `Z` and `X` hold the containers of their items, so a
    /// variable or an element there is compiled as the only item of a list.
    fn compile_list_infix_operand(&mut self, meta: MetaKind, op: &str, operand: &Expr) {
        let written = operand.peel_parens();
        if op.is_empty() && matches!(meta, MetaKind::Zip | MetaKind::Cross) {
            let variable = match written {
                Expr::Var(name)
                    if !name.starts_with('=')
                        && !Self::is_desugar_temp_name(name)
                        && !self.decont_scalar_params.contains(name) =>
                {
                    Some(name)
                }
                _ => None,
            };
            if variable.is_some() || Self::is_one_element(written) {
                self.compile_expr(&Expr::ArrayLiteral(vec![written.clone()]));
                let slot = variable.and_then(|name| self.local_map.get(name).copied());
                let variable =
                    variable.map(|name| self.code.add_constant(Value::str(name.clone())));
                self.code.emit(OpCode::ListInfixItem { variable, slot });
                return;
            }
        }
        self.compile_expr(operand);
        if op.is_empty() && matches!(meta, MetaKind::Zip | MetaKind::Cross) {
            self.keep_slice_containers(operand);
        }
        if matches!(meta, MetaKind::Zip) {
            self.emit_array_target_itemize("@", operand);
        }
    }

    /// Compile a cross/zip meta-op operand for a container-identity op
    /// (`=:=`/`!=:=`), preserving each scalar-var element's container so the
    /// runtime compares container identity rather than value. A list literal
    /// (`($a,$b)`) tags each scalar-var element with `WrapVarRef` (instead of
    /// `Itemize`, which would decontainerize it); a bare scalar var operand is
    /// wrapped directly. Everything else compiles normally.
    fn compile_meta_identity_operand(&mut self, operand: &Expr) {
        match operand {
            Expr::ArrayLiteral(elems) => {
                self.with_escape(true, |c| {
                    for elem in elems {
                        c.compile_expr(elem);
                        if let Expr::Var(name) = elem
                            && !name.contains("::")
                        {
                            c.emit_wrap_var_ref(name);
                        } else if Self::expr_is_scalar_var(elem) {
                            c.code.emit(OpCode::Itemize);
                        }
                    }
                });
                self.code.emit(OpCode::MakeArray(elems.len() as u32));
            }
            Expr::Var(name) if !name.contains("::") => {
                self.compile_expr(operand);
                self.emit_wrap_var_ref(name);
            }
            _ => self.compile_expr(operand),
        }
    }

    /// Whether `op`, under `R`, takes a chain of operands in one call: the
    /// junction operators, the set operators and the list forms of `Z` / `X`.
    // Cost: O(1).
    fn is_reversible_list_op(op: &str) -> bool {
        matches!(op, "|" | "&" | "^" | ",")
            || op.starts_with(['Z', 'X'])
            || matches!(op, "(|)" | "(&)" | "(-)" | "(^)" | "(+)" | "(.)")
            || matches!(
                op,
                "\u{222a}" | "\u{2229}" | "\u{2216}" | "\u{2296}" | "\u{228e}" | "\u{228d}"
            )
    }

    /// Compile `X` or `Z` over an assignment infix; `false`, with nothing
    /// emitted, when `op` is no assignment.
    // Cost: O(n), n = size of the operands.
    fn compile_meta_assign(
        &mut self,
        meta_kind: MetaKind,
        op: &str,
        left: &Expr,
        right: &Expr,
    ) -> bool {
        // `@a Z»-=« @b` assigns what `Z»-«` yields for each pair. A reversed
        // assignment (`(5, 6) ZR-= @a`) writes the right operand, so it runs
        // with the operands, and the arrows of a hyper infix, turned round.
        let hyper = hyper_infix_parts(op);
        let inner = hyper.map_or(op, |(_, inner)| inner);
        let (inner, reversed) = reversed_assign_op(inner).unwrap_or((inner, false));
        let (left, right) = if reversed {
            (right, left)
        } else {
            (left, right)
        };
        let spelled;
        let op = match hyper {
            Some(_) if inner == "=" => "=",
            Some(([l, r], _)) if crate::rakuast::function_meta::is_assignment_op(inner) => {
                let [l, r] = if reversed {
                    [r.mirrored(), l.mirrored()]
                } else {
                    [l, r]
                };
                let base = &inner[..inner.len() - 1];
                spelled = format!("{}{base}{}=", l.spelling(), r.spelling());
                spelled.as_str()
            }
            Some(_) => return false,
            None => inner,
        };
        // X/Z meta-assignment: `@a X[+=] @b`, `@a Z[+=] @b`. The inner op is an
        // in-place assignment operator, so each cross/zip pair mutates the
        // corresponding left cell and the mutated left container is written back
        // to the lvalue. The expression value is the Seq of per-op assignment
        // results (which, for `X`, differs from the mutated container).
        if let Some(target) = Self::meta_assign_writeback_target(op, left) {
            self.compile_expr(left);
            self.compile_expr(right);
            self.code.emit(OpCode::MetaOpAssign {
                meta: meta_kind,
                op: Symbol::intern(op),
                right_outer: reversed,
            });
            // The MetaOpAssign pushes [result_seq, mutated_left]; store the
            // mutated container (top) back into the lvalue, leaving the Seq.
            self.emit_set_named_var(&target);
            return true;
        }
        // Any other left side (`($a, $b) X+= 1`, `@a.values X+= 1`) is a list of
        // containers the operator assigns through (#23204).
        if op == "=" || crate::rakuast::function_meta::is_assignment_op(op) {
            self.compile_assign_targets(left, false);
            self.code.emit(OpCode::Dup);
            self.compile_expr(right);
            self.code.emit(OpCode::MetaOpAssign {
                meta: meta_kind,
                op: Symbol::intern(op),
                right_outer: reversed,
            });
            self.code.emit(OpCode::AssignThroughTargets(
                crate::opcode::ThroughSource::Meta,
            ));
            return true;
        }
        false
    }

    /// If `op` is an in-place assignment operator (`+=`, `~=`, `**=`, `min=`, …)
    /// and `left` is a simple lvalue variable, return the name to write the
    /// mutated container back to (`@a`, `$a`). Comparison operators that merely
    /// end in `=` (`==`, `<=`, `=~=`, …) are not assignments. Returns `None`
    /// when the op is not an assignment or the left operand is not a plain
    /// variable lvalue.
    fn meta_assign_writeback_target(op: &str, left: &Expr) -> Option<String> {
        // The topic may stand for the element it aliases: `$_ X= 3` stores
        // through the name, as `$_ = 3` does.
        if op == "=" && matches!(left, Expr::Var(name) if name == "_") {
            return Some("_".to_string());
        }
        if !crate::rakuast::function_meta::is_assignment_op(op) {
            return None;
        }
        match left {
            Expr::ArrayVar(name) => Some(format!("@{name}")),
            Expr::Var(name) => Some(name.clone()),
            // Any other left side is assigned through its containers
            // (`compile_assign_targets`), a slice included.
            _ => None,
        }
    }

    /// `operand` as the block a declared thunking operator receives; a
    /// constant, and with `keep_blocks` a block literal, is passed as it is.
    // Cost: O(n), n = size of `operand`.
    fn thunk_operand(&mut self, operand: &Expr, keep_blocks: bool) -> Expr {
        if self.is_constant_operand(operand)
            || (keep_blocks && Self::is_closure_literal_arg(operand))
        {
            return operand.clone();
        }
        Expr::AnonSub {
            body: vec![Stmt::Expr(operand.clone())],
            is_rw: false,
            is_raw: false,
            is_block: true,
            doc: Default::default(),
        }
    }

    /// Whether `operand` is known at compile time: a literal, a bare name of a
    /// type or constant, or a list of those.
    // Cost: O(n), n = size of `operand`.
    // ast-walkers: allow -- looks through parentheses and list items only
    fn is_constant_operand(&mut self, operand: &Expr) -> bool {
        match operand {
            Expr::Literal(_) | Expr::BareWord(_) | Expr::Whatever => true,
            Expr::Grouped(inner) => self.is_constant_operand(inner),
            Expr::Spelled(spelled) => self.is_constant_operand(&spelled.expr),
            Expr::ArrayLiteral(items) => items.iter().all(|item| self.is_constant_operand(item)),
            _ => self.const_operand(operand).is_some(),
        }
    }

    /// Compile InfixFunc (atan2, sprintf, flip-flop, etc.).
    pub(super) fn compile_expr_infix_func(
        &mut self,
        name: &str,
        left: &Expr,
        right: &[Expr],
        modifier: &Option<String>,
    ) {
        // A declared `andthen` / `orelse` / `notandthen` / `xx` receives the
        // operand the core operator runs on demand as a block.
        let thunked_left;
        let thunked_right: Vec<Expr>;
        let (left, right) = match name {
            "xx" if modifier.is_none() => {
                thunked_left = self.thunk_operand(left, false);
                (&thunked_left, right)
            }
            "andthen" | "orelse" | "notandthen" if modifier.is_none() => {
                thunked_right = (right.iter())
                    .map(|operand| self.thunk_operand(operand, true))
                    .collect();
                (left, thunked_right.as_slice())
            }
            _ => (left, right),
        };
        // A lexical `&infix:<op>` is what the operator calls, whether or not
        // there is a builtin of that name (#23987).
        if modifier.is_none()
            && let Some(callee) = self.lexical_infix_named(name)
        {
            self.note_lexical_infix_call(&callee);
            let mut args = Vec::with_capacity(1 + right.len());
            args.push(left.clone());
            args.extend(right.iter().cloned());
            self.compile_expr(&Expr::CallOn {
                target: Box::new(Expr::CodeVar(callee)),
                args,
            });
            return;
        }
        if modifier.is_none()
            && matches!(name, "any" | "all" | "one" | "none")
            && right.len() == 1
            && let Expr::BareWord(mop_name) = left
            && matches!(mop_name.as_str(), "WHAT" | "HOW")
            && let Expr::ArrayLiteral(junction_args) = &right[0]
        {
            let normalized = Expr::Call {
                name: Symbol::intern(mop_name),
                args: vec![Expr::Call {
                    name: Symbol::intern(name),
                    args: junction_args.clone(),
                    listop: false,
                }],
                listop: false,
            };
            self.compile_expr(&normalized);
            return;
        }
        let flip_flop_mode = match name {
            "ff" => Some((false, false, false)),
            "^ff" => Some((true, false, false)),
            "ff^" => Some((false, true, false)),
            "^ff^" => Some((true, true, false)),
            "fff" => Some((false, false, true)),
            "^fff" => Some((true, false, true)),
            "fff^" => Some((false, true, true)),
            "^fff^" => Some((true, true, true)),
            _ => None,
        };
        if let Some((exclude_start, exclude_end, is_fff)) = flip_flop_mode
            && right.len() == 1
            && modifier.is_none()
        {
            // The operator is on or off per clone of the block it is in, as a
            // `state` variable of that block is.
            let state_name = format!("__mutsu_flip_flop_{}", self.tmp_counter);
            self.tmp_counter += 1;
            let state_slot = self.alloc_local(&state_name);
            let off = self.code.add_constant(Value::int(0));
            self.code.emit(OpCode::LoadConst(off));
            let key = super::compile_session::state_key(
                &self.current_package,
                &state_name,
                self.code.ops.len(),
                crate::ast::var_marks::DeclSite::default(),
            );
            self.code.state_locals.push((state_slot as usize, key));
            self.code.emit(OpCode::StateVarInit(state_slot, key));
            let ff_idx = self.code.emit(OpCode::FlipFlopExpr {
                lhs_end: 0,
                rhs_end: 0,
                state_slot,
                exclude_start,
                exclude_end,
                is_fff,
            });
            self.compile_expr(left);
            self.code.patch_flip_flop_lhs_end(ff_idx);
            self.compile_expr(&right[0]);
            self.code.patch_flip_flop_rhs_end(ff_idx);
            return;
        }
        // For junction operators (|, &, ^), flatten chains of same-name
        // InfixFunc nodes so the user-defined operator is called once
        // with all operands (list-associative behavior).
        if modifier.is_none() && matches!(name, "|" | "&" | "^") && right.len() == 1 {
            let mut operands = Vec::new();
            // Collect rightmost operands from the chain
            operands.extend(right.iter());
            let mut current = left;
            while let Expr::InfixFunc {
                name: inner_name,
                left: inner_left,
                right: inner_right,
                modifier: inner_mod,
            } = current
            {
                if inner_name != name || inner_mod.is_some() || inner_right.len() != 1 {
                    break;
                }
                operands.extend(inner_right.iter());
                current = inner_left.as_ref();
            }
            if operands.len() > 1 {
                operands.reverse();
                self.compile_expr(current);
                for op in &operands {
                    self.compile_expr(op);
                }
                let name_idx = self.code.add_constant(Value::str(name.to_string()));
                self.code.emit(OpCode::InfixFunc {
                    name_idx,
                    right_arity: operands.len() as u32,
                    modifier_idx: None,
                });
                return;
            }
        }
        // `compile_call_arg`, not a plain `compile_expr`: a user-defined
        // `infix:<op>` sub can declare either parameter `is rw` (French's
        // `my &infix:<plus_égal> = sub ($a is rw, $b) { $a += $b }`, called as
        // `$x plus_égal 5`), and only `compile_call_arg` attaches the
        // `WrapVarRef` metadata a variable operand needs for that binding to
        // reach the caller's own container — a plain `compile_expr` always
        // leaves a bare value on the stack, which is what made every such
        // call die "expects a writable container (variable) as an argument".
        // A subscript operand (`@a[1] plus_égal 5`) hands the element's own
        // location to a parameter that binds the caller's container, through
        // the same named-callee producer a `g(@a[1])` call uses. Not under a
        // meta-operator (`R` swaps the operands at run time, so the syntactic
        // position is not the parameter's).
        let infix_callee = (modifier.is_none()
            && (matches!(left, Expr::Index { .. })
                || right.iter().any(|r| matches!(r, Expr::Index { .. }))))
        .then(|| format!("infix:<{name}>"));
        // A closure literal operand (`{ $n++ } xxx 3`) is handed to the
        // operator's routine exactly as a call argument is, so it is an
        // escaping closure (`is_closure_literal_arg`): a lexical it writes is
        // boxed into a cell the creating frame shares, rather than reaching
        // that frame only through the call's return merge (ADR-12529 §3,
        // slice 26).
        self.compile_named_callee_arg(
            infix_callee.as_deref(),
            Some(0),
            left,
            Self::is_closure_literal_arg(left),
        );
        for (i, r) in right.iter().enumerate() {
            // ADR-0021 I2/I3: a trailing colonpair adverb (`1 / 3 :round`,
            // appended into `right` by `attach_trailing_adverbs`) is a
            // genuine named argument to the user-defined `infix:<op>` sub —
            // mint the named flavour, not the data default. Same
            // bareword-fat-arrow/colonpair shape `is_named_arg_expr`
            // recognizes elsewhere; a real operand that happens to be this
            // exact shape (rare) was equally adverb-classified before this
            // ADR, since this dispatch has always read only value flavour.
            if matches!(r, Expr::Binary { op, .. } if *op == crate::token_kind::TokenKind::FatArrow)
            {
                self.mint_named_pair = true;
            }
            self.compile_named_callee_arg(
                infix_callee.as_deref(),
                Some(i as u32 + 1),
                r,
                Self::is_closure_literal_arg(r),
            );
        }
        let operands: Vec<&Expr> = std::iter::once(left).chain(right).collect();
        self.reread_late_written_operands(&operands, |c, arg, _| c.compile_call_arg(arg));
        // An operator an enclosing block's `use` may have imported
        // (ADR-8751 stage 2); a list-associative chain (`1 op 2 op 3`) takes
        // all its operands.
        if modifier.is_none() {
            self.emit_lex_import_infix(name);
        }
        let name_idx = self.code.add_constant(Value::str(name.to_string()));
        // Unshared, so the routine-state scan can tell a `!` modifier from a
        // `$!` name (`CompiledCode::scan_routine_state`).
        let modifier_idx = modifier
            .as_ref()
            .map(|m| self.code.add_unshared_constant(Value::str(m.clone())));
        self.code.emit(OpCode::InfixFunc {
            name_idx,
            right_arity: right.len() as u32,
            modifier_idx,
        });
    }
}

/// One arrow of a hyper infix.
#[derive(Clone, Copy, PartialEq, Eq)]
enum HyperArrow {
    /// `»` or `>>`.
    Right,
    /// `«` or `<<`.
    Left,
}

impl HyperArrow {
    // Cost: O(1).
    fn spelling(self) -> char {
        match self {
            Self::Right => '\u{00BB}',
            Self::Left => '\u{00AB}',
        }
    }

    // Cost: O(1).
    fn mirrored(self) -> Self {
        match self {
            Self::Right => Self::Left,
            Self::Left => Self::Right,
        }
    }

    /// Whether this arrow, before the infix, lets the left operand stretch.
    // Cost: O(1).
    fn dwims_left(self) -> bool {
        self == Self::Left
    }

    /// Whether this arrow, after the infix, lets the right operand stretch.
    // Cost: O(1).
    fn dwims_right(self) -> bool {
        self == Self::Right
    }
}

/// The arrows of a hyper infix (`»-=«`) and the infix between them.
// Cost: O(1).
fn hyper_infix_parts(op: &str) -> Option<([HyperArrow; 2], &str)> {
    let arrow = |ascii: &str| {
        if ascii == ">>" || ascii == "\u{00BB}" {
            HyperArrow::Right
        } else {
            HyperArrow::Left
        }
    };
    let marks = ["\u{00BB}", "\u{00AB}", ">>", "<<"];
    let open = marks.into_iter().find(|mark| op.starts_with(mark))?;
    let rest = &op[open.len()..];
    let close = marks.into_iter().find(|mark| rest.ends_with(mark))?;
    let inner = &rest[..rest.len() - close.len()];
    (!inner.is_empty()).then_some(([arrow(open), arrow(close)], inner))
}

/// The assignment infix a reversed one (`R-=`, `Rmax=`, `R=`) assigns with and
/// whether its operands are swapped (`RR-=` swaps them back), or `None` when
/// `op` is not one.
// Cost: O(n), n = length of `op`.
fn reversed_assign_op(op: &str) -> Option<(&str, bool)> {
    let base = op.trim_start_matches('R');
    let reversals = op.len() - base.len();
    (reversals > 0 && (base == "=" || crate::rakuast::function_meta::is_assignment_op(base)))
        .then_some((base, !reversals.is_multiple_of(2)))
}
