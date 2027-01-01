use super::*;
use crate::opcode::{HyperTargetVar, SubscriptKind};
use crate::symbol::Symbol;

impl Compiler {
    /// Compile method call on indexed target: `.VAR` on `@a[0]` / `%h<k>` / `@sh[0;0]`
    pub(super) fn compile_expr_method_var_on_index(&mut self, target: &Expr) {
        if let Some(source_name) = self.var_on_index_source_name(target) {
            // Read the element with the ordinary subscript machinery and hand
            // the result to `__mutsu_index_var_meta` along with the name of the
            // container it came from. The builtin needs the value itself for
            // every source whose elements are NOT `Scalar` containers -- a
            // `Map`, and (ADR-0040 slice 3) a `List`/`Seq`/`Range` -- where
            // `.VAR` IS the element; for a real `Array`/`Hash` it discards the
            // value and answers from the container's metadata. Compiling the
            // whole subscript here also keeps the indexed expression's side
            // effects to exactly one evaluation.
            // The subscript goes along too: a missing element's container is
            // named after it (`@b[5]`, #19080).
            let index_slot = if let Expr::Index {
                target: index_target,
                index,
                is_positional,
                ..
            } = target
            {
                self.compile_expr(index_target);
                let slot = self.compile_var_meta_index(index);
                self.code.emit(OpCode::IndexVarRef {
                    is_positional: *is_positional,
                });
                Some(slot)
            } else {
                self.compile_expr(target);
                None
            };
            let name_idx = self.code.add_constant(Value::str(source_name));
            self.code.emit(OpCode::LoadConst(name_idx));
            if let Some(slot) = index_slot {
                self.code.emit(OpCode::GetLocal(slot));
            }
            let builtin_idx = self
                .code
                .add_constant(Value::str("__mutsu_index_var_meta".to_string()));
            self.code.emit(OpCode::CallFunc {
                name_idx: builtin_idx,
                arity: if index_slot.is_some() { 3 } else { 2 },
                arg_sources_idx: None,
                literal_native_args: 0,
                static_arg_types: crate::opcode::StaticArgTypes::NONE,
            });
            return;
        }
        // The source container has no NAME: a chained subscript (`%d<a><b>`,
        // `@g[0][1]` -- the parent is the intermediate value `%d<a>`, which
        // lives under no variable) or a subscript of a literal (`[1,2][0]`).
        // Raku still answers from the parent -- `[1,2][0].VAR` is `Scalar`
        // while `(1,2)[0].VAR` is `Int` -- so put the parent on the stack next
        // to the element instead of naming it. `Dup` after compiling the
        // parent is what keeps this to ONE evaluation of the parent
        // expression, which matters as soon as it has side effects
        // (`@a[f()][0].VAR`).
        if let Expr::Index {
            target: index_target,
            index,
            is_positional,
            ..
        } = target
        {
            self.compile_expr(index_target);
            self.mark_trailing_slip_as_cells(index_target);
            self.code.emit(OpCode::Dup);
            let index_slot = self.compile_var_meta_index(index);
            self.code.emit(OpCode::IndexVarRef {
                is_positional: *is_positional,
            });
            self.code.emit(OpCode::GetLocal(index_slot));
            let builtin_idx = self
                .code
                .add_constant(Value::str("__mutsu_anon_index_var_meta".to_string()));
            self.code.emit(OpCode::CallFunc {
                name_idx: builtin_idx,
                arity: 3,
                arg_sources_idx: None,
                literal_native_args: 0,
                static_arg_types: crate::opcode::StaticArgTypes::NONE,
            });
        }
    }

    /// The `Any` keyword, which the parser folds to a type-object literal
    /// where every other type word stays a `BareWord`.
    pub(super) fn is_any_type_literal(target: &Expr) -> bool {
        matches!(
            target,
            Expr::Literal(v) if matches!(v.view(), crate::ast::LitView::Package(name) if name == crate::sym!("Any"))
        )
    }

    /// Whether `target` is a `for ... -> $p` parameter read through its own
    /// value-bound slot (`BindingFlags::readonly_loop_param`, #19625). A
    /// method call on it has no variable to write back to: it is compiled
    /// as a call on the value, like a call on a literal, so a mutating
    /// method (an `is rw` invocant such as `subst-mutate`) is refused as
    /// rakudo refuses it on a readonly parameter.
    pub(super) fn is_readonly_loop_param_var(&self, target: &Expr) -> bool {
        let slot = match target {
            Expr::Var(name) => self.local_map.get(name.as_str()),
            Expr::ArrayVar(name) => self.local_map.get(format!("@{name}").as_str()),
            _ => None,
        };
        slot.is_some_and(|&slot| {
            self.code
                .binding_descs
                .get(slot as usize)
                .is_some_and(|d| d.flags.readonly_loop_param())
        })
    }

    /// Compile method call on variable target (needs writeback).
    /// `lists_variable` says that the call is `$x.list`, not `@$x`.
    pub(super) fn compile_expr_method_on_var(
        &mut self,
        target: &Expr,
        name: &Symbol,
        args: &[Expr],
        modifier: &Option<char>,
        quoted: bool,
        lists_variable: bool,
    ) {
        // `$bag.pairs` read for the containers: the variable is still the one
        // the weights are written back to.
        let named = super::list_item_cells::held_scalar(target).unwrap_or(target);
        let target_name = match named {
            // A sigil-less constant is reached through its term key (#9962).
            // RakuAST lowers `Type::Simple(Any)` to a bareword. Resolve it
            // through the term namespace, just like the parser's folded Any
            // literal, so a same-named `$Any` slot cannot lend its container
            // to the type object. Lexical term aliases and `my \\Any` also
            // live in that namespace and remain dynamically resolved.
            Expr::BareWord(n) if n == "Any" => crate::term_names::term_key(n),
            // A constructor call does not write its type receiver. Keep the
            // ordinary bareword key so raw constructor arguments retain
            // their source containers through the existing call path.
            Expr::BareWord(n) if name.as_str() == "new" => self.sigilless_storage_key(n),
            // An EVAL'd term can come from the caller's lexical constant;
            // this compile unit cannot see its declaration. Use the term key
            // chosen for an unknown sigilless assignment target.
            Expr::BareWord(n) => self
                .sigilless_assign_target_key(n)
                .unwrap_or_else(|| n.clone()),
            // The parser folds the `Any` keyword to a type-object literal.
            // It names no variable (a plain `Any` key would collide with a
            // scalar `$Any`, and the root env holds a `Nil` slot under it), so
            // it takes a term key, which a mutator refuses as a containerless
            // type object (`Any.push(1)`, #14107).
            Expr::Literal(_) => crate::term_names::term_key("Any"),
            Expr::DoStmt(stmt) => {
                match crate::ast::decl_compound_assign::declared(stmt).unwrap_or(stmt) {
                    Stmt::VarDecl { name, .. } => name.clone(),
                    _ => unreachable!(),
                }
            }
            other => match Self::assigned_scalar_name(other) {
                Some(assigned) => assigned.to_string(),
                None => other.var_key().expect("a variable method target"),
            },
        };
        // `.dynamic` on an array/hash variable reports whether the *variable* is
        // a dynamic (`@*a`/`%*h`) one — the container's dynamism, exactly like
        // `.VAR.dynamic` (which mutsu already resolves via `is_var_dynamic`).
        // `$x.dynamic` operates on the contained value (Int/Str have no
        // `.dynamic`), so only `@`/`%` — which pass the container itself to the
        // method — are rerouted here; scalars fall to normal dispatch. A literal
        // `[1,2,3].dynamic` (no variable) reaches the value-level `.dynamic`
        // (native, always False), matching raku.
        //
        // `.name` is the same container property: rakudo answers it from the
        // container descriptor, so it equals `.VAR.name` -- the declaring
        // variable, followed through a parameter bind (`sub f(@x) { @x.name }`
        // reports the caller's `@b`), and the `our`/`state`/attribute name
        // the `.VAR` path knows. A Hash/Array reached as a value (`$x.name`,
        // a `\m` param, `self` in a mixed-in role) reads the descriptor
        // natively (`native_method_0arg`).
        let method = name.resolve();
        if (method == "dynamic" || method == "name")
            && args.is_empty()
            && modifier.is_none()
            && !quoted
            && matches!(target, Expr::ArrayVar(_) | Expr::HashVar(_))
        {
            let via_var = Expr::MethodCall {
                target: Box::new(Expr::MethodCall {
                    target: Box::new(target.clone()),
                    name: Symbol::intern("VAR"),
                    args: Vec::new(),
                    modifier: None,
                    quoted: false,
                    sugar: false,
                }),
                name: *name,
                args: Vec::new(),
                modifier: None,
                quoted: false,
                sugar: false,
            };
            self.compile_expr(&via_var);
            return;
        }
        // A mutating call on `@OUTER::a` writes its result back to the binding
        // `OUTER::` names, which past a shadow is reached through its own key
        // (#10827, #10857).
        let own_pad = self.own_pad_write(&target_name).is_some();
        let target_name = match self.outer_write_target(&target_name, false) {
            // A receiver the scope lacks is read as `Nil`, not stored to.
            Some(_) if own_pad && self.outer_write_undeclared(&target_name) => target_name,
            Some(outer) => outer,
            None => target_name,
        };
        // A private aggregate attribute receiver is addressed through its slot
        // (ADR-18356 D2): allocate it before the slot-keyed fast paths below.
        self.private_aggregate_attr_slot(&target_name);
        // Fast path: @arr.push(single_expr) with no modifiers → ArrayPush opcode
        // Only for local variables (not captured closures) to avoid COW env
        // sync issues. Custom positional containers captured by a closure use
        // the ordinary method receiver path, which resolves their live value.
        if name.as_str() == "push"
            && args.len() == 1
            && modifier.is_none()
            && !quoted
            // ADR-0070: `Array.push` accepts no named argument, so
            // `@a.push(:zzz)` is a no-op in raku. This opcode stores whatever
            // single value it is handed, with no notion of named-ness, so a
            // named call site has to take the general dispatch path (which
            // swallows the adverb no row of the method binds).
            && !Self::is_named_arg_expr(&args[0])
            && matches!(target, Expr::ArrayVar(_))
            && self.code.locals.contains(&target_name)
            // The slot of a block that ended is not the variable's.
            && (self.local_map.contains_key(&target_name)
                || target_name.starts_with(['@', '%'])
                    && crate::value::attr_twigil_base(&target_name).is_some())
        {
            for arg in args {
                // This bypasses the ordinary method-call argument loop below.
                // A pushed closure survives the call, so preserve its escape
                // verdict for captured-local cell boxing (#7546).
                self.compile_method_arg_with_escape(arg, Self::is_closure_literal_arg(arg));
            }
            // When the pushed argument is a bare container variable (`@a.push(@b)`
            // / `@a.push(%h)`), record its name so the VM can share a cell with
            // the source (Raku stores the container by reference, not a snapshot).
            let value_source_idx = match &args[0] {
                Expr::ArrayVar(n) => Some(self.code.add_constant(Value::str(format!("@{}", n)))),
                Expr::HashVar(n) => Some(self.code.add_constant(Value::str(format!("%{}", n)))),
                _ => None,
            };
            let target_slot = self
                .local_map
                .get(&target_name)
                .copied()
                .or_else(|| self.private_aggregate_attr_slot(&target_name));
            let target_name_idx = self.variable_name_constant(&target_name);
            self.code.emit(OpCode::ArrayPush {
                target_name_idx,
                target_slot,
                value_source_idx,
            });
            return;
        }
        // ADR-0057: `.VAR` on a captured/free scalar needs the SAME decl-site
        // boxing guarantee `WrapVarRef` sites get, so a reflection Instance
        // built from the shared cell's own address (see the VAR dispatch in
        // `methods_mut_dispatch.rs`) is identical no matter which frame calls
        // `.VAR` — the target's container must actually exist as a shared
        // cell by the time a nested closure/named-sub/method reads it, not
        // just when the SAME frame that declared it reads it back. Restricted
        // to a bare `$`-sigil variable target (matching ADR-0032 D1's own
        // `$`-only restriction) so `@`/`%` and non-variable targets (`$!`,
        // sigilless attrs) are unaffected.
        if name.as_str() == "VAR"
            && args.is_empty()
            && modifier.is_none()
            && !quoted
            && matches!(target, Expr::Var(_))
        {
            self.register_container_ref_capture_if_free(&target_name);
            // ADR-21433 D1: the own slot this `.VAR` reflects, so the slot is
            // boxed at its declaration when a closure cell-ifies it anyway.
            if Self::is_plain_lexical_name(&target_name)
                && let Some(&slot) = self.local_map.get(target_name.as_str())
                && !self.code.var_reflected_slots.contains(&slot)
            {
                self.code.var_reflected_slots.push(slot);
            }
        }
        self.hoist_late_receiver(target, name.as_str(), args);
        self.compile_expr(target);
        // `$x.list` of a value that is no list holds `$x` itself.
        if lists_variable
            && Self::is_plain_lexical_name(&target_name)
            && !self.is_readonly_param_operand(target)
        {
            self.emit_list_of_variable(&target_name);
        }
        let arity = args.len() as u32;
        let arg_sources_idx = self.add_arg_sources_constant(args);
        let mname = name.resolve();
        // `$s.substr-rw(...)` returns a Proxy that reads and writes `$s` by
        // name; keep it env-synced (see the sub form in `expr_call.rs`, #9200).
        if mname == "substr-rw"
            && modifier.is_none()
            && let Expr::Var(var_name) = target
        {
            self.note_atomic_env_sync_target(var_name, false);
        }
        let esc = Self::method_escapes_closure_args(&mname);
        // `Pair.new($k, $v)` binds its value parameter raw, so the built Pair's
        // value aliases `$v`'s container (write-through, traps.rakudoc; only the
        // 2-positional form — the named form and the key decontainerize). Tag the
        // value argument with `WrapVarRef` — the same capture the fat-arrow
        // `key => $var` path uses — and let the CallMethodMut exec box the source
        // local into a shared cell when the receiver really is the native Pair
        // type (any other receiver unwraps to the plain value).
        let pair_of_two = is_core_type_term(target, "Pair")
            && name.as_str() == "new"
            && modifier.is_none()
            && !quoted
            && args.len() == 2;
        let pair_value_capture = pair_of_two
            && !matches!(args[1].peel_parens(), Expr::Var(n) if self.is_readonly_scalar_param(n))
            && self.raw_arg_container_name(&args[1]).is_some();
        // `List.new(1, $v)` is a `**@` slurpy over raw arguments: the List holds
        // `$v`'s container, as the literal `(1, $v)` does. Tagged as above.
        // `Map.new("k", $v)` gives each value a container when an argument is
        // in one.
        let list_item_capture = (is_core_type_term(target, "List")
            || is_core_type_term(target, "Map"))
            && name.as_str() == "new"
            && modifier.is_none()
            && !quoted;
        let attribute_value_capture = mname == "set_value"
            && modifier.is_none()
            && !quoted
            && args.len() == 2
            && self.raw_arg_container_name(&args[1]).is_some();
        let immutable_topic_cb = self.method_binds_immutable_topic(target, &mname);
        let positional_indices = Self::arg_positional_indices(args);
        let deferred_slips = Self::deferred_slips(args);
        // The call compiles to `CallMethodMut` (see the emit below), whose site
        // resolves a lazy `:$var` argument before reading its arguments.
        let lazy_named_ok = !(target_name == "!" || (target_name == "/" && mname != "VAR"));
        // The `CallMethodMut` site builds its literal named arguments' Pairs
        // itself (`method_named_args`); a deferred slip reorders the stack,
        // so its positions would not be the arguments' indices.
        let out_of_band_ok = lazy_named_ok && deferred_slips.is_empty();
        let mut named_entries: Vec<crate::opcode::NamedArgEntry> = Vec::new();
        self.expect_late_writes_in(args);
        for (i, arg) in args.iter().enumerate() {
            if self.compile_deferred_slip(&deferred_slips, i, arg) {
                continue;
            }
            if out_of_band_ok
                && let Some((key, value, kind)) =
                    self.out_of_band_method_named_arg(arg, &args[i + 1..])
            {
                let arg_esc = esc
                    && (Self::is_closure_literal_arg(value)
                        || matches!(mname.as_str(), "then" | "tap" | "act" | "start"));
                self.with_escape(arg_esc, |s| s.compile_expr(value));
                let wrap = match (kind, value) {
                    (super::method_named_args::MethodNamedValue::LazyVar, Expr::Var(name)) => {
                        let (name_idx, slot) = self.named_value_wrap(name);
                        Some((name_idx, slot, crate::opcode::NOT_A_LOCAL))
                    }
                    _ => None,
                };
                let readonly = kind == super::method_named_args::MethodNamedValue::Readonly;
                let key_idx = self.code.add_constant(Value::str(key.clone()));
                named_entries.push(crate::opcode::NamedArgEntry {
                    pos: i as u32,
                    sym: crate::symbol::Symbol::intern(&key),
                    key,
                    key_idx,
                    wrap,
                    readonly,
                });
                continue;
            }
            self.lazy_named_arg_value = if lazy_named_ok {
                Self::lazy_named_arg_value_addr(arg)
            } else {
                0
            };
            let cells = self.method_argument_source(&mname, arg);
            let arg = cells.as_ref().unwrap_or(arg);
            if !(pair_value_capture || attribute_value_capture)
                && (list_item_capture && self.compile_held_argument(arg)
                    || !list_item_capture
                        && self.compile_method_choice_arg(
                            &mname,
                            positional_indices[i],
                            i as u32,
                            arg,
                        ))
            {
                continue;
            }
            if !(list_item_capture || pair_value_capture || attribute_value_capture)
                && self.compile_nested_method_arg(&mname, positional_indices[i], i as u32, arg)
            {
                continue;
            }
            // Only the closure literal itself is escaping (see
            // `is_closure_literal_arg`); the legacy `then`/`tap`/`act`/`start`
            // names keep marking every argument, as they always did.
            let arg_esc = esc
                && (Self::is_closure_literal_arg(Self::unwrap_named_arg_value(arg))
                    || matches!(mname.as_str(), "then" | "tap" | "act" | "start"));
            self.pending_immutable_topic_block = immutable_topic_cb && Self::is_bare_block_arg(arg);
            self.pending_callback_native = self.callback_native_type(target, &mname, arg);
            self.pending_topic_site_block = matches!(mname.as_str(), "map" | "grep" | "first")
                && Self::is_bare_block_arg(arg)
                && (immutable_topic_cb || !Self::receiver_topic_decided_at_run_time(target));
            self.pending_topic_by_item_block = matches!(mname.as_str(), "map" | "grep" | "first")
                && Self::is_bare_block_arg(arg)
                && Self::makes_list_of_values(target);
            self.pending_changes_mapped_array = Self::changes_mapped_array(target, &mname, arg);
            self.compile_method_arg_with_escape(arg, arg_esc);
            self.lazy_named_arg_value = 0;
            self.pending_immutable_topic_block = false;
            self.pending_topic_site_block = false;
            self.pending_topic_by_item_block = false;
            self.pending_changes_mapped_array = false;
            self.pending_callback_native = None;
            self.mark_slip_arg(arg, i, |c| crate::opcode::RwArgCallee::Method {
                name_idx: c.code.add_constant(Value::str(mname.clone())),
            });
            // ADR-0067's argument producer, method-callee half: the invocant
            // was pushed before this loop started, so the VM can ask the real
            // callee's signature even though its class is not knowable here.
            if Self::may_hand_out_container(arg) {
                let name_idx = self.code.add_constant(Value::str(mname.clone()));
                self.mark_arg_as_rw_container_candidate_callee(
                    crate::opcode::RwArgCallee::Method { name_idx },
                    positional_indices[i],
                    i as u32,
                    arg,
                );
            } else if matches!(Self::peel_assign_parens(arg), Expr::Index { .. }) {
                let name_idx = self.code.add_constant(Value::str(mname.clone()));
                self.mark_arg_index_as_container_candidate_callee(
                    crate::opcode::RwArgCallee::Method { name_idx },
                    Self::asked_positional(positional_indices[i], arg),
                    i as u32,
                    arg,
                );
            }
            if list_item_capture {
                let source = match arg.peel_parens() {
                    // A readonly parameter holds no container.
                    Expr::Var(n) if !n.contains("::") && !self.is_readonly_scalar_param(n) => {
                        Some(n.clone())
                    }
                    decl @ Expr::DoStmt(_) => Self::method_arg_decl_slot_name(decl),
                    _ => None,
                };
                if let Some(n) = source {
                    self.emit_wrap_var_ref(&n);
                }
            }
            if (pair_value_capture || attribute_value_capture)
                && i == 1
                && let Some(n) = self.raw_arg_container_name(arg)
            {
                // ADR-0021's `ContainerizePair` (just emitted above by
                // `compile_method_arg_with_escape`, since a bare `$v` is not
                // a syntactically-named arg) is semantically inert here —
                // `Pair.new`'s value parameter is bound raw, not classified
                // by named-ness. It used to have to be popped back off to
                // preserve a GetGlobal-immediately-followed-by-WrapVarRef
                // adjacency a peephole scan required; ADR-0032 D1 replaced
                // that scan with an unconditional check inside
                // `emit_wrap_var_ref` itself (does `n` resolve to a local of
                // THIS frame?), which does not care what op precedes it, so
                // the op is simply left in place now.
                self.emit_wrap_var_ref(&n);
            }
        }
        self.reread_late_written_args(Some((target, mname.as_str())), args, &deferred_slips);
        self.emit_deferred_slip_args(&deferred_slips, args, |c| {
            crate::opcode::RwArgCallee::Method {
                name_idx: c.code.add_constant(Value::str(mname.clone())),
            }
        });
        let name_idx = self.add_method_name_constant(name, args);
        let modifier_idx =
            modifier.map(|m| self.code.add_unshared_constant(Value::str(m.to_string())));
        // Use CallMethod (non-mut) for read-only special variables like $!
        // so they benefit from the Nil dispatch path in CallMethod. `$/` is
        // the same: a method call on it (`$/.subst(...)`) must not write the
        // env `$/` a nested match/subst produced back over a `$/` parameter.
        // `.VAR` still needs the variable's name (its container metadata).
        if target_name == "!" || (target_name == "/" && name.resolve() != "VAR") {
            self.code.emit(OpCode::CallMethod {
                name_idx,
                arity,
                modifier_idx,
                quoted,
                arg_sources_idx,
            });
        } else {
            let target_slot = self
                .local_map
                .get(&target_name)
                .copied()
                .or_else(|| self.private_aggregate_attr_slot(&target_name));
            let target_name_idx = self.variable_name_constant(&target_name);
            let named_spec_idx = (!named_entries.is_empty()).then(|| {
                self.code
                    .add_named_arg_spec(crate::opcode::NamedArgsSpec::new(named_entries))
            });
            self.note_coercion_receiver(Some(name.as_str()), args, target);
            self.code.emit(OpCode::CallMethodMut {
                name_idx,
                arity,
                target_name_idx,
                target_slot,
                modifier_idx,
                quoted,
                arg_sources_idx,
                named_spec_idx,
            });
        }
        self.mark_bare_args_site(args);
    }

    /// Compile method call on indexed target with mutating method.
    /// e.g., `%hash<key>.push(4)` or `@array[0].push(5)`
    ///
    /// Container identity (§3.2): the method mutates the element's shared
    /// node in place, so there is NO post-call writeback. push/append/
    /// unshift/prepend autovivify a missing element via `IndexElemAutoviv`
    /// before the call (`my @a; @a[2].push(3)`); pop/shift/splice do not
    /// autovivify (Raku dies without growing the container) and dispatch
    /// through `CallMethodMut` on a temp binding so the full mut-path
    /// semantics (WhateverCode splice offsets, X::OutOfRange, typed empty
    /// Failures, ...) apply to the removed-element result.
    pub(super) fn compile_expr_method_on_index(
        &mut self,
        target: &Expr,
        name: &Symbol,
        args: &[Expr],
        modifier: &Option<char>,
        quoted: bool,
    ) {
        if let Expr::Index {
            target: idx_target,
            index: idx_key,
            is_positional,
            ..
        } = target
        {
            let var_name = self.postfix_index_name(idx_target).unwrap_or_default();
            let target_slot = self.local_map.get(&var_name).copied();
            let name_resolved = name.resolve();
            let arity = args.len() as u32;
            let modifier_idx =
                modifier.map(|m| self.code.add_unshared_constant(Value::str(m.to_string())));
            let var_name_idx = self.variable_name_constant(&var_name);
            self.compile_expr(idx_target);
            self.compile_expr(idx_key);
            self.code.emit(OpCode::IndexElemAutoviv {
                name_idx: var_name_idx,
                is_positional: *is_positional,
                target_slot,
                viv_hash: false,
            });
            for (i, arg) in args.iter().enumerate() {
                self.compile_method_arg(arg);
                if name_resolved == "set_value"
                    && modifier.is_none()
                    && !quoted
                    && args.len() == 2
                    && i == 1
                    && let Some(source) = self.raw_arg_container_name(arg)
                {
                    self.emit_wrap_var_ref(&source);
                }
            }
            let name_idx = self.code.add_constant(Value::str(name_resolved));
            self.code.emit(OpCode::CallMethod {
                name_idx,
                arity,
                modifier_idx,
                quoted,
                arg_sources_idx: None,
            });
        } else {
            unreachable!()
        }
    }

    /// Compile a mutating method on a *nested* Index target
    /// (`%h<a><b>.push(1)`, `@a[0]<x>[1].pop`) with NO post-call writeback
    /// (container identity §3.2), mirroring `compile_expr_method_on_index`:
    /// each intermediate subscript is loaded as an element-for-mutation via
    /// `IndexElemAutoviv` and bound to a temp, so a missing intermediate is
    /// autovivified (push family only — Raku's pop/shift/splice die without
    /// growing anything) through the named index-assign machinery into the
    /// parent's shared node. The fresh intermediate's kind follows the NEXT
    /// subscript (positional → Array, associative → Hash). The final level
    /// reuses the single-level machinery on `tmp[last_key]`, whose CallMethod
    /// mutates the element's shared node in place.
    pub(super) fn compile_expr_nested_method_on_index(
        &mut self,
        target: &Expr,
        name: &Symbol,
        args: &[Expr],
        modifier: &Option<char>,
        quoted: bool,
    ) {
        // Flatten the subscript chain: chain[0] is the innermost key
        // (closest to the base expression).
        let mut chain: Vec<(&Expr, bool)> = Vec::new();
        let mut base = target;
        while let Expr::Index {
            target: inner,
            index,
            is_positional,
            ..
        } = base
        {
            chain.push((index.as_ref(), *is_positional));
            base = inner;
        }
        chain.reverse();
        debug_assert!(chain.len() >= 2);

        // Load the base container and pick the name the first level's
        // autoviv stores through. A non-variable base (`f()<x><y>.push`,
        // `$obj.attr<a><b>.push`) is bound to a temp: the temp's value is
        // node-shared with the produced container, so a store through the
        // temp name writes through to the real container.
        let (mut cur_name, mut cur_slot) = match self.postfix_index_name(base) {
            Some(n) => {
                let slot = self.local_map.get(&n).copied();
                self.compile_expr(base);
                (n, slot)
            }
            None => {
                self.compile_expr(base);
                let tmp = format!("__mutsu_tmp_nested_base_{}", self.code.constants.len());
                let tmp_idx = self.code.add_constant(Value::str(tmp.clone()));
                self.emit_store_by_name(tmp_idx);
                self.emit_read_by_name(tmp_idx);
                (tmp, None)
            }
        };

        // Chain the intermediate levels (every key but the last): the stack
        // holds the current container; load/autoviv the element and rebind
        // the temp that the next level stores through.
        let (&(last_key, last_positional), inters) = chain.split_last().unwrap();
        for (j, &(key, is_positional)) in inters.iter().enumerate() {
            let next_positional = chain[j + 1].1;
            let name_idx = self.variable_name_constant(&cur_name);
            self.compile_expr(key);
            self.code.emit(OpCode::IndexElemAutoviv {
                name_idx,
                is_positional,
                target_slot: cur_slot,
                viv_hash: !next_positional,
            });
            let tmp = format!("__mutsu_tmp_nested_lvl_{}", self.code.constants.len());
            let tmp_idx = self.code.add_constant(Value::str(tmp.clone()));
            self.emit_store_by_name(tmp_idx);
            if j + 1 < inters.len() {
                self.emit_read_by_name(tmp_idx);
            }
            cur_name = tmp;
            cur_slot = None;
        }

        // Final level: single-level element-mutation machinery on the temp.
        let final_target = Expr::Index {
            target: Box::new(Expr::Var(cur_name)),
            index: Box::new(last_key.clone()),
            is_positional: last_positional,
            spelling: Default::default(),
        };
        self.compile_expr_method_on_index(&final_target, name, args, modifier, quoted);
    }

    /// Does a `.map`/`.grep`/`.first` written directly against `target` bind
    /// its callback's implicit `$_` to an item with no container of its own?
    ///
    /// Reuses the `for`-loop oracle
    /// ([`Compiler::for_iterable_yields_bare_items`]): `(1, 2).map({ $_ = 5 })`
    /// and `for 1, 2 { $_ = 5 }` are the same rejection in raku, for the same
    /// reason. Conservative — a variable/derived receiver answers `false`, so
    /// `@a.map({ $_ = 5 })` and every shape mutsu cannot prove bare keep
    /// today's writable topic. See [`crate::opcode::CompiledCode::immutable_topic`].
    pub(super) fn method_binds_immutable_topic(&self, target: &Expr, mname: &str) -> bool {
        // `.first` scans with the same topic binding `.grep` does — its matcher
        // block reaches `vm_call_on_value`, which already consults
        // `CompiledCode::immutable_topic` — so `(1, 2).first({ $_ = 5 })` is the
        // same rejection. `@a.first({ $_ = 5 })` keeps writing through, unless
        // `@a` was itself `:=`-bound to a provably-bare Positional.
        matches!(mname, "map" | "grep" | "first")
            && self
                .receiver_provably_yields_bare_items(super::list_item_cells::behind_pairs(target))
    }

    /// The native type of the items `target.name` calls its block `arg` with.
    // Cost: O(1).
    fn callback_native_type(&self, target: &Expr, name: &str, arg: &Expr) -> Option<String> {
        (matches!(name, "map" | "grep" | "first")
            && matches!(
                arg,
                Expr::AnonSub { is_block: true, .. }
                    | Expr::AnonSubParams { .. }
                    | Expr::Lambda { .. }
            ))
        .then(|| self.native_item_type(target))
        .flatten()
    }

    /// A receiver whose syntax says nothing about whether its elements are
    /// containers: a plain `$` variable, a sigilless term (a `\it`
    /// parameter, a constant), a call, a list literal or a `.values` call. Its `.map`/`.grep`/`.first` block is not
    /// "site decided" unless it is provably bare, so the run time decides from
    /// the receiver's List-vs-Array identity and, for a `List`, from each
    /// element (#16949: `sub a(\it) { it.map({ --$_ }) }` called with
    /// `(1, 2)` must refuse the write, as raku does).
    // Cost: O(1).
    pub(super) fn receiver_topic_decided_at_run_time(mut target: &Expr) -> bool {
        target = super::list_item_cells::behind_pairs(target);
        while let Expr::Grouped(inner) = target {
            target = inner;
        }
        Self::makes_list_of_values(target)
            || matches!(target, Expr::Var(_) | Expr::BareWord(_))
            // A routine answers a list of containers or of values, whichever
            // its body made (`sub f { @a[0, 1] }`, `sub f { (1, 2) }`).
            || matches!(target, Expr::Call { .. } | Expr::CallOn { .. })
            // An element that is a list: a value of its own.
            || matches!(target, Expr::Index { index, .. } if matches!(index.as_ref(), Expr::Literal(_)))
            // A literal that mixes variables and values (`($x, 2)`), or its
            // elements in another order (`($x, 2).reverse`).
            || matches!(target, Expr::ArrayLiteral(_))
            || matches!(target, Expr::MethodCall { target, name, args, .. }
                if args.is_empty()
                    && matches!(name.as_str(), "reverse" | "kv")
                    && Self::list_literal_has_bare_items(target))
            // A zero-argument `.values` yields containers for a Hash or an
            // Array but the values themselves for a `Map` or a bare-valued
            // hash (#19839): only the run time knows which it got.
            || matches!(target, Expr::MethodCall { name, args, .. }
                if args.is_empty() && name.as_str() == "values")
            // A chain that hands on the containers it finds: an item without
            // one is a value of its own.
            || super::list_item_cells::reads_held_cells(target)
            // The pieces of a string and the keys of a hash are values, and so is
            // what `xx` repeats.
            || matches!(target, Expr::MethodCall { name, .. }
                if matches!(
                    name.as_str(),
                    "comb" | "words" | "split" | "lines" | "ords" | "chrs" | "keys"
                ))
            || matches!(target, Expr::Call { name, .. }
                if matches!(name.as_str(), "comb" | "words" | "split" | "lines"))
            || matches!(target, Expr::Binary { op: TokenKind::Ident(name), .. } if name == "xx")
            // What a `$` variable lists: one value has no container there.
            || matches!(target, Expr::MethodCall { target, name, args, .. }
                if args.is_empty()
                    && matches!(name.as_str(), "List" | "Seq" | "cache" | "flat")
                    && (matches!(target.peel_parens(), Expr::Var(_))
                        || Self::list_literal_has_bare_items(target)))
    }

    /// Whether the callback `code` answers a value that its last expression
    /// computes (`{ $_ + 1 }`, `* + 1`).
    // Cost: O(d), d = nesting of that expression.
    fn computes_value(code: &Expr) -> bool {
        match code {
            Expr::AnonSub { body, .. }
            | Expr::AnonSubParams { body, .. }
            | Expr::Lambda { body, .. } => matches!(
                crate::ast::last_value_stmt(body, crate::ast::TailSkip::Markers),
                Some(Stmt::Expr(value)) if Self::expr_yields_container_less_value(value)
            ),
            Expr::WhateverCurry(value, _) => Self::expr_yields_container_less_value(value),
            _ => false,
        }
    }

    /// See [`crate::opcode::CompiledCode::changes_mapped_array`]; `block` is an
    /// argument of `target.method`.
    // Cost: O(1) unless `target` is an array variable; else O(n), n = size of
    // the block.
    fn changes_mapped_array(target: &Expr, method: &str, block: &Expr) -> bool {
        let (Expr::ArrayVar(array), Expr::AnonSub { body, is_block, .. }) =
            (target.peel_parens(), block)
        else {
            return false;
        };
        *is_block
            && matches!(method, "map" | "grep" | "first")
            && super::body_scans::changes_elements_of(body, array)
    }

    /// Whether `target` makes a new list whose items are values, save for the
    /// containers it hands on (`@a.kv`): what it holds without a container is
    /// immutable. Of the `.map` blocks only one that plainly computes its
    /// value counts: the container that another one answers may be lost here.
    // Cost: O(1), plus the nesting of a `.map` block's last expression.
    fn makes_list_of_values(target: &Expr) -> bool {
        match target.peel_parens() {
            // The pairs of a hash.
            Expr::MethodCall { target, name, .. }
                if matches!(name.as_str(), "sort" | "list" | "List" | "Seq") =>
            {
                matches!(target.peel_parens(), Expr::HashVar(_))
            }
            Expr::MethodCall { name, args, .. } if name.as_str() == "map" => {
                args.first().is_some_and(Self::computes_value)
            }
            Expr::MethodCall { name, .. } => matches!(
                name.as_str(),
                "antipairs"
                    | "batch"
                    | "categorize"
                    | "classify"
                    | "combinations"
                    | "invert"
                    | "keys"
                    | "kv"
                    | "maxpairs"
                    | "minpairs"
                    | "pairup"
                    | "permutations"
                    | "pick"
                    | "produce"
                    | "rotor"
                    | "snip"
            ),
            Expr::Call { name, args, .. } => {
                name.as_str() == "map" && args.first().is_some_and(Self::computes_value)
            }
            Expr::MetaOp { meta, .. } => matches!(meta.as_str(), "Z" | "X"),
            Expr::Gather(_) | Expr::HyperOp { .. } | Expr::HyperMethodCall { .. } => true,
            Expr::Binary { op, .. } => {
                matches!(op, TokenKind::DotDotDot | TokenKind::DotDotDotCaret)
            }
            _ => false,
        }
    }

    /// A directly-written bare block argument (`{ ... }`), the only shape whose
    /// implicit topic this call site can speak for.
    pub(super) fn is_bare_block_arg(arg: &Expr) -> bool {
        matches!(arg, Expr::AnonSub { is_block: true, .. })
    }

    /// Compile `<delete_target>[<delete_index>]:delete` by BINDING the target to
    /// a temp and deleting through it: `my $t := <delete_target>; $t[<index>]
    /// :delete`.
    ///
    /// The bind shares the target's `ContainerRef` cell, so the removal reaches
    /// the real container; evaluating the target onto the stack and running
    /// `DeleteIndexExpr` over the popped value instead deletes from a temporary
    /// and silently loses it. The rewritten inner delete names a plain variable,
    /// so it takes the `DeleteIndexNamed` path and cannot recurse back here.
    fn compile_delete_through_bound_temp(
        &mut self,
        delete_target: &Expr,
        delete_index: &Expr,
        is_positional: bool,
    ) {
        self.compile_through_bound_temp(delete_target, delete_index, is_positional, |entry| {
            Expr::MethodCall {
                target: Box::new(entry),
                name: Symbol::intern("DELETE-KEY"),
                args: Vec::new(),
                modifier: None,
                quoted: false,
                sugar: false,
            }
        });
    }

    /// Compile `my $t := <container>; <with>($t[<index>])`: `container` is
    /// evaluated once, and what `with` removes leaves the container itself.
    pub(super) fn compile_through_bound_temp(
        &mut self,
        container: &Expr,
        index: &Expr,
        is_positional: bool,
        with: impl FnOnce(Expr) -> Expr,
    ) {
        let tmp = format!("__mutsu_nested_del_{}", self.code.constants.len());
        let bind_decl = Stmt::VarDecl {
            marks: Default::default(),
            anonymous: false,
            name: tmp.clone(),
            expr: container.clone(),
            type_constraint: None,
            is_state: false,
            is_our: false,
            is_dynamic: false,
            is_export: false,
            export_tags: Vec::new(),
            custom_traits: Vec::new(),
            has_initializer: false,
            constant: None,
            bind: Some(crate::ast::bind_decl::BindKind::Scalar),
            where_constraint: None,
        };
        let used = with(Expr::Index {
            target: Box::new(Expr::Var(tmp)),
            index: Box::new(index.clone()),
            is_positional,
            spelling: Default::default(),
        });
        self.compile_expr(&Expr::desugar_block(vec![
            crate::ast::var_marks::with_bound_mark(bind_decl),
            Stmt::Expr(used),
        ]));
    }

    /// Whether the base of a subscript chain can hand a vivifying method a
    /// location: an aggregate variable, a plain lexical scalar (boxed into a
    /// cell by the chain), another subscript over such a base, or a value that
    /// is not a variable at all. Other scalars (attributes, dynamics,
    /// package-qualified names) are reached by name and stay on the name-based
    /// `IndexElemAutoviv` path.
    // Cost: O(d), d = subscript depth of the chain.
    pub(super) fn vivifying_chain_root_supported(&self, base: &Expr) -> bool {
        let mut base = base.peel_parens();
        while let Expr::Index { target, index, .. } = base {
            if matches!(index.as_ref(), Expr::Whatever | Expr::HyperWhatever) {
                return false;
            }
            base = target.peel_parens();
        }
        match base {
            Expr::ArrayVar(_) | Expr::HashVar(_) => true,
            Expr::DoStmt(_) => Self::declared_scalar(base).is_some(),
            Expr::Var(name) => Self::is_plain_lexical_name(name),
            Expr::BareWord(name) => {
                self.sigilless_locals.contains(name.as_str())
                    || self.constant_vars_in_scope.contains(name.as_str())
            }
            // A value that is not a variable at all.
            Expr::MethodCall { .. } | Expr::Call { .. } | Expr::CallOn { .. } => true,
            _ => false,
        }
    }

    /// Compile the base of a vivifying subscript receiver in container mode
    /// (the mode a `:=` bind to a subscript uses): a plain scalar is read as its
    /// cell and every intermediate subscript as a deferred location, so the final
    /// `IndexInvocantRef { vivify }` can walk-create the missing levels.
    pub(super) fn compile_vivifying_receiver_base(&mut self, base: &Expr) {
        let saved_av = self.scalar_bind_autovivify;
        let saved_terminal = self.bind_terminal;
        let saved_nested = self.compile_nested_index_bind_source;
        self.scalar_bind_autovivify = true;
        self.bind_terminal = false;
        self.compile_nested_index_bind_source = true;
        if !self.emit_bind_chain_raw_target(base) {
            self.compile_expr(base);
        }
        self.scalar_bind_autovivify = saved_av;
        self.bind_terminal = saved_terminal;
        self.compile_nested_index_bind_source = saved_nested;
    }

    /// Compile method call on non-variable target (no writeback needed).
    pub(super) fn compile_expr_method_generic(
        &mut self,
        target: &Expr,
        name: &Symbol,
        args: &[Expr],
        modifier: &Option<char>,
        quoted: bool,
    ) {
        // A `.map` block in two forms (`list_item_cells.rs`): everything here
        // goes by the block as written, and only its code is made twice.
        let own_map = match args {
            [arg] => super::list_item_cells::own_map_blocks(arg),
            _ => None,
        };
        let args = own_map.map_or(args, |(block, _)| std::slice::from_ref(block));
        let containers_block = own_map.map(|(_, containers)| containers);
        // Lower index :delete adverb to dedicated delete opcodes.
        if *name == crate::sym!("DELETE-KEY")
            && args.is_empty()
            && modifier.is_none()
            && let Expr::Index {
                target: delete_target,
                index: delete_index,
                is_positional: delete_positional,
                ..
            } = target
        {
            // Nested `:delete` (`%h<a><x>:delete`, `@a[0][1]:delete`): the delete
            // target is itself a subscript, so there is no simple name to write the
            // modified container back through — the generic `DeleteIndexExpr` path
            // would delete from a copy and lose it. Bind a temp to the nested slot
            // (`my $t := %h<a>`) — which shares its `ContainerRef` cell — and delete
            // through it, so the deletion reaches the real inner container.
            if matches!(delete_target.as_ref(), Expr::Index { .. }) {
                self.compile_delete_through_bound_temp(
                    delete_target,
                    delete_index,
                    *delete_positional,
                );
                return;
            }
            if let Some(var_name) = self.written_container_name(delete_target) {
                if Self::index_assign_target_requires_eval(delete_target) {
                    self.compile_expr(delete_target);
                    self.code.emit(OpCode::Pop);
                }
                self.compile_expr(delete_index);
                let slot = self.delete_container_slot(&var_name);
                let name_idx = self.variable_name_constant(&var_name);
                self.emit_lex_import_subscript(*delete_positional);
                self.note_subscript_key(delete_index, *delete_positional);
                self.code.emit(OpCode::DeleteIndexNamed(
                    name_idx,
                    slot,
                    SubscriptKind::from_is_positional(*delete_positional),
                ));
            } else {
                // The delete target is an arbitrary expression: an accessor
                // (`$obj.attr<a b>:delete`), or
                // an `is rw`/`return-rw` CALL whose result is the very
                // container to delete from (`Crane::At.at($root, @path){$step}
                // :delete`, and `at-rw(%h)<do>:delete` reduced). Pushing that
                // result on the stack and running `DeleteIndexExpr` over it
                // deletes from the popped temporary, so the deletion is lost —
                // even though binding the identical expression to a variable and
                // deleting through THAT reaches the real container. So take the
                // same temp-bind route the nested-subscript case above takes,
                // rather than the stack form. `DeleteIndexExpr` survives for the
                // `:exists:delete` compiler path, which has its own target.
                self.compile_delete_through_bound_temp(
                    delete_target,
                    delete_index,
                    *delete_positional,
                );
            }
            return;
        }
        // `::.EXISTS-KEY("Int")`, `::.AT-KEY("Int")`: what the subscript of
        // the stash asks for.
        if let Expr::PseudoStash(stash) = target
            && matches!(stash.as_str(), "::" | "LEXICAL::")
            && modifier.is_none()
            && let [key @ Expr::Literal(_)] = args
            && (*name == crate::sym!("EXISTS-KEY") || *name == crate::sym!("AT-KEY"))
        {
            let entry = Expr::Index {
                target: Box::new(target.clone()),
                index: Box::new(key.clone()),
                is_positional: false,
                spelling: Default::default(),
            };
            if *name == crate::sym!("AT-KEY") {
                self.compile_expr(&entry);
            } else {
                self.compile_expr_exists(
                    &entry,
                    false,
                    crate::ast::DeleteAdverb::Absent,
                    &None,
                    &crate::ast::ExistsAdverb::None,
                );
            }
            return;
        }
        if *name == crate::sym!("DELETE-KEY")
            && args.is_empty()
            && modifier.is_none()
            && let Expr::Call {
                name: sub_name,
                args: sub_args,
                ..
            } = target
            && *sub_name == Symbol::intern("__mutsu_subscript_adverb")
        {
            let mut call_args = sub_args.clone();
            call_args.push(Expr::Binary {
                left: Box::new(Expr::Literal(crate::ast::Literal::str_from("delete"))),
                op: crate::token_kind::TokenKind::FatArrow,
                right: Box::new(Expr::Literal(crate::ast::Literal::TRUE)),
                form: Default::default(),
            });
            self.compile_expr(&Expr::Call {
                name: *sub_name,
                args: call_args,
                listop: false,
            });
            return;
        }
        // `@a[...]:delete:kv` (delete listed first) reaches the compiler as
        // `DELETE-KEY` on an `Index` carrying a single `:k`/`:v`/`:p`/`:kv` adverb
        // pair (`"kv" => True`, `:!kv` => `"kv" => False`). Route it to the same
        // `__mutsu_subscript_adverb` slice path with the `delete` flag set, so the
        // key/value slice is computed *and* the addressed slots are removed.
        if *name == crate::sym!("DELETE-KEY")
            && modifier.is_none()
            && let Expr::Index {
                target: idx_target,
                index: idx_index,
                ..
            } = target
            && args.len() == 1
            && let Expr::Binary {
                left,
                op: crate::token_kind::TokenKind::FatArrow,
                right,
                ..
            } = &args[0]
            && let Expr::Literal(mode_lit) = left.as_ref()
            && let crate::ast::LitView::Str(mode) = mode_lit.view()
            && matches!(mode, "k" | "v" | "p" | "kv")
            && let Expr::Literal(pos_lit) = right.as_ref()
            && let crate::ast::LitView::Bool(positive) = pos_lit.view()
        {
            let mode_str = if positive {
                mode.to_string()
            } else {
                format!("not-{}", mode)
            };
            let var_name = self.postfix_index_name(idx_target).unwrap_or_default();
            let call_args = vec![
                (**idx_target).clone(),
                (**idx_index).clone(),
                Expr::Literal(crate::ast::Literal::str(mode_str)),
                Expr::Literal(crate::ast::Literal::str(var_name)),
                Expr::Binary {
                    left: Box::new(Expr::Literal(crate::ast::Literal::str_from("delete"))),
                    op: crate::token_kind::TokenKind::FatArrow,
                    right: Box::new(Expr::Literal(crate::ast::Literal::TRUE)),
                    form: Default::default(),
                },
            ];
            self.compile_expr(&Expr::Call {
                name: Symbol::intern("__mutsu_subscript_adverb"),
                args: call_args,
                listop: false,
            });
            return;
        }
        // A method on a multidimensional slice receives the selected elements
        // as writable containers.  Cookie::Jar and similar code use
        // `%hash{*;*}.map({ $_ = ... })` to normalize values in place; a plain
        // read here would decontainerize the slice before `map` sees it.
        self.hoist_late_receiver(target, name.as_str(), args);
        match target {
            Expr::MultiDimIndex {
                target: index_target,
                dimensions,
                is_positional,
            } if dimensions.iter().any(is_slice_dimension) => {
                self.compile_expr(index_target);
                for dimension in dimensions {
                    self.compile_expr(dimension);
                }
                self.code.emit(OpCode::MultiDimIndexBindRef {
                    ndims: dimensions.len() as u32,
                    is_positional: *is_positional,
                });
            }
            // The parser represents a one-dimensional static slice such as
            // `%h<a b>` or `.{*;*;*}` as an Index whose index is an
            // ArrayLiteral. Lower the associative form through the same
            // container-producing opcode as a MultiDimIndex so a following
            // mutating method receives writable element cells.
            Expr::Index {
                target: index_target,
                index,
                is_positional: false,
                ..
            } if let Expr::ArrayLiteral(dimensions) = index.as_ref()
                && dimensions
                    .iter()
                    .all(|dimension| matches!(dimension, Expr::Whatever)) =>
            {
                self.compile_expr(index_target);
                for dimension in dimensions {
                    self.compile_expr(dimension);
                }
                self.code.emit(OpCode::MultiDimIndexBindRef {
                    ndims: dimensions.len() as u32,
                    is_positional: false,
                });
            }
            // A vivifying method on a subscript (`@a[1].push`, `%h<a><b>.push`,
            // `$x{k}.push`): the receiver is compiled as a location chain so an
            // undefined element, or an undefined intermediate level, is vivified
            // through the location (ADR-13823).
            Expr::Index {
                target: index_target,
                index,
                is_positional,
                ..
            } if crate::compile_shared::vivifies_undefined_receiver(name.as_str())
                && self.vivifying_chain_root_supported(index_target) =>
            {
                self.compile_vivifying_receiver_base(index_target);
                self.compile_subscript_index(index);
                self.note_subscript_key(index, *is_positional);
                self.code.emit(OpCode::Index {
                    is_positional: *is_positional,
                });
            }
            // `S.AT-KEY(k)` on a sigilless binding (`\SELF`) holding a
            // missing element's deferred token: the token itself is the
            // receiver, so `AT-KEY` extends its path (`deferred_token_below`)
            // instead of reading `Any` (Rakudo::Slippy::Semilist's recursive
            // `SELF.AT-KEY(idx)` descent, #21875).
            Expr::BareWord(bare)
                if crate::sym_in!(*name, "AT-KEY" | "AT-POS")
                    && args.len() == 1
                    && modifier.is_none()
                    && self.sigilless_locals.contains(bare.as_str()) =>
            {
                if !self.emit_bind_chain_raw_target(target) {
                    self.compile_expr(target);
                }
            }
            _ if Self::method_iterates_receiver_elements(name.as_str())
                && self.emit_slice_locations(target) => {}
            _ => self.compile_expr(target),
        }
        // A vivifying method on a public `is rw` attribute accessor
        // (`$o.attr.push(1)`) needs the attribute's container to store the
        // fresh Array into; the marker asks the accessor read for it (ADR-13823).
        // Inert for every other zero-argument call, which ignores the flag.
        // A method that replaces its receiver's value (`$o.s.subst-mutate`)
        // needs the attribute's container to store the new value into.
        let writes_value = crate::compile_shared::writes_receiver_value(name.as_str());
        if (writes_value || crate::compile_shared::vivifies_undefined_receiver(name.as_str()))
            && matches!(
                target,
                Expr::MethodCall { args, modifier: None, quoted: false, .. } if args.is_empty()
            )
        {
            self.mark_trailing_method_call_as_accessor_ref();
        }
        // ADR-0067's subscript-receiver producer: a raw invocant parameter binds
        // the caller's container, and for `@a[0].mut` / `%h<a>.mut` the only
        // place that container can come from is the subscript itself — the
        // trailing `CallMethod` carries no receiver name and the element's value
        // has already been read onto the stack. Rawness is not statically
        // knowable (it depends on the element's runtime type), so the swap is
        // unconditional and the gate is at run time.
        if Self::method_iterates_receiver_elements(name.as_str()) {
            self.mark_trailing_slip_as_cells(target);
        }
        self.mark_trailing_index_as_invocant_ref(
            target,
            crate::compile_shared::vivifies_undefined_receiver(name.as_str()),
            Self::method_iterates_receiver_elements(name.as_str()),
            writes_value,
        );
        let arity = args.len() as u32;
        let arg_sources_idx = self.add_arg_sources_constant(args);
        let mname = name.resolve();
        let esc = Self::method_escapes_closure_args(&mname);
        let immutable_topic_cb = self.method_binds_immutable_topic(target, &mname);
        let positional_indices = Self::arg_positional_indices(args);
        let deferred_slips = Self::deferred_slips(args);
        self.expect_late_writes_in(args);
        for (i, arg) in args.iter().enumerate() {
            if self.compile_deferred_slip(&deferred_slips, i, arg) {
                continue;
            }
            let cells = self.method_argument_source(&mname, arg);
            let arg = cells.as_ref().unwrap_or(arg);
            if self.compile_method_choice_arg(&mname, positional_indices[i], i as u32, arg) {
                continue;
            }
            if self.compile_nested_method_arg(&mname, positional_indices[i], i as u32, arg) {
                continue;
            }
            // See the sibling loop in `compile_expr_method_call`.
            let arg_esc = esc
                && (Self::is_closure_literal_arg(Self::unwrap_named_arg_value(arg))
                    || matches!(mname.as_str(), "then" | "tap" | "act" | "start"));
            self.pending_immutable_topic_block = immutable_topic_cb && Self::is_bare_block_arg(arg);
            self.pending_callback_native = self.callback_native_type(target, &mname, arg);
            self.pending_topic_site_block = matches!(mname.as_str(), "map" | "grep" | "first")
                && Self::is_bare_block_arg(arg)
                && (immutable_topic_cb || !Self::receiver_topic_decided_at_run_time(target));
            self.pending_topic_by_item_block = matches!(mname.as_str(), "map" | "grep" | "first")
                && Self::is_bare_block_arg(arg)
                && Self::makes_list_of_values(target);
            self.pending_changes_mapped_array = Self::changes_mapped_array(target, &mname, arg);
            if let Some(containers) = containers_block {
                self.compile_own_map_block(&mname, arg, containers, arg_esc);
            } else {
                self.compile_method_arg_with_escape(arg, arg_esc);
            }
            self.pending_immutable_topic_block = false;
            self.pending_topic_site_block = false;
            self.pending_topic_by_item_block = false;
            self.pending_changes_mapped_array = false;
            self.pending_callback_native = None;
            self.mark_slip_arg(arg, i, |c| crate::opcode::RwArgCallee::Method {
                name_idx: c.code.add_constant(Value::str(mname.clone())),
            });
            if mname == "set_value"
                && modifier.is_none()
                && !quoted
                && args.len() == 2
                && i == 1
                && let Some(source) = self.raw_arg_container_name(arg)
            {
                self.emit_wrap_var_ref(&source);
            }
            // ADR-0067's argument producer, as in the sibling loop: this path
            // serves a receiver that is not a plain variable (`S.new.take(...)`,
            // a chained call), whose invocant `compile_expr(target)` above has
            // already pushed.
            if Self::may_hand_out_container(arg) {
                let name_idx = self.code.add_constant(Value::str(mname.clone()));
                self.mark_arg_as_rw_container_candidate_callee(
                    crate::opcode::RwArgCallee::Method { name_idx },
                    positional_indices[i],
                    i as u32,
                    arg,
                );
            } else if matches!(Self::peel_assign_parens(arg), Expr::Index { .. }) {
                let name_idx = self.code.add_constant(Value::str(mname.clone()));
                self.mark_arg_index_as_container_candidate_callee(
                    crate::opcode::RwArgCallee::Method { name_idx },
                    Self::asked_positional(positional_indices[i], arg),
                    i as u32,
                    arg,
                );
            }
        }
        self.reread_late_written_args(Some((target, mname.as_str())), args, &deferred_slips);
        self.emit_deferred_slip_args(&deferred_slips, args, |c| {
            crate::opcode::RwArgCallee::Method {
                name_idx: c.code.add_constant(Value::str(mname.clone())),
            }
        });
        // `.VAR` (ADR-22082 D2): the op answers the invocant the target left
        // on the stack, its container kept, or the Proxy itself.
        if *name == crate::sym!("VAR") && args.is_empty() && modifier.is_none() && !quoted {
            self.code
                .emit(OpCode::MopMacro(crate::opcode::MopMacroKind::Var));
            return;
        }
        let name_idx = self.add_method_name_constant(name, args);
        let modifier_idx =
            modifier.map(|m| self.code.add_unshared_constant(Value::str(m.to_string())));
        self.note_coercion_receiver(Some(name.as_str()), args, target);
        self.code.emit(OpCode::CallMethod {
            name_idx,
            arity,
            modifier_idx,
            quoted,
            arg_sources_idx,
        });
        self.mark_bare_args_site(args);
    }

    /// Compile the block argument of `.map` for an invocant, already on the
    /// stack, that may have a method `name` of its own: `block` for that one,
    /// `containers` for the built-in one.
    // Cost: O(n), n = AST nodes of the two blocks.
    fn compile_own_map_block(
        &mut self,
        name: &str,
        block: &Expr,
        containers: &Expr,
        escaping: bool,
    ) {
        let pending = (
            self.pending_immutable_topic_block,
            self.pending_topic_site_block,
            self.pending_topic_by_item_block,
            self.pending_changes_mapped_array,
        );
        let name_idx = self.code.add_constant(Value::str(name.to_string()));
        self.code.emit(OpCode::HasOwnMethod(name_idx));
        let to_containers = self.code.emit(OpCode::JumpIfFalse(0));
        self.compile_method_arg_with_escape(block, escaping);
        let to_end = self.code.emit(OpCode::Jump(0));
        self.code.patch_jump(to_containers);
        (
            self.pending_immutable_topic_block,
            self.pending_topic_site_block,
            self.pending_topic_by_item_block,
            self.pending_changes_mapped_array,
        ) = pending;
        self.compile_method_arg_with_escape(containers, escaping);
        self.code.patch_jump(to_end);
    }

    /// Whether `target.name_expr` compiles as the call `name_expr(target)`.
    /// A call evaluates its callee first, so one of the two has to be free of
    /// side effects for the order of a method call to be kept.
    // Cost: O(d), d = the depth of the subscripts and parentheses.
    pub(super) fn calls_code_on_receiver(target: &Expr, name_expr: &Expr) -> bool {
        let code = Self::called_code(name_expr);
        match code {
            // Compiled by name (`compile_expr_dynamic_method`).
            Expr::CodeVar(_) => !matches!(name_expr, Expr::CodeVar(_)),
            Expr::AnonSub { .. } | Expr::AnonSubParams { .. } | Expr::Lambda { .. } => true,
            _ => Self::effect_free_read(target) || Self::effect_free_read(code),
        }
    }

    /// The code `$x.&(EXPR)` calls: EXPR itself. `&(...)` is an item
    /// contextualizer, and the item of a method object would hide its
    /// signature from the arguments.
    // Cost: O(d), d = the depth of the parentheses.
    pub(super) fn called_code(name_expr: &Expr) -> &Expr {
        match name_expr.peel_parens() {
            Expr::Contextualizer {
                kind: crate::ast::ContextKind::Item,
                inner,
            } => inner.peel_parens(),
            code => code,
        }
    }

    /// The receiver of `target.&f` as the first argument of the call. It is
    /// always positional, even a literal colonpair (`:42foo.&f`), which as a
    /// bare call argument would be a named.
    // Cost: O(n), n = the receiver's tree.
    pub(super) fn receiver_as_argument(target: &Expr) -> Expr {
        if Self::is_named_arg_expr(target) {
            Expr::PositionalPair(Box::new(target.clone()))
        } else {
            target.clone()
        }
    }

    /// Compile dynamic method call: target."$name"(args)
    pub(super) fn compile_expr_dynamic_method(
        &mut self,
        target: &Expr,
        name_expr: &Expr,
        args: &[Expr],
        modifier: &Option<char>,
        quoted: bool,
    ) {
        // `$x.&f(args)` IS `f($x, args)`: the invocant is passed as the first
        // positional argument of a plain call, so it binds as its container —
        // an `is rw` first parameter writes back to `$x`, and a multi picks
        // the rw candidate exactly as the direct call does (String::Fields'
        // `$foo.&apply-fields($sf)`). Compiled as that call rather than as a
        // method dispatch that only ever saw the invocant's value.
        if modifier.is_none()
            && !quoted
            && let Expr::CodeVar(_) = name_expr
        {
            let mut call_args = Vec::with_capacity(args.len() + 1);
            call_args.push(Self::receiver_as_argument(target));
            call_args.extend(args.iter().cloned());
            // A plain unqualified name is the call `f($x, args)` itself, so it
            // takes the direct-call path (the positional light call, a resolved
            // multi cache) instead of resolving `&f` at run time and binding
            // through the general binder, ~12x the instructions of `f($x)`.
            // `Expr::Call` already sends a visible `my &f` / enclosing lexical
            // sub to the code-variable form, so those keep their meaning.
            if let Expr::CodeVar(name) = name_expr
                && !name.contains("::")
                // An identifier only: `.&?BLOCK`, `.&*f` (a dynamic variable)
                // and the like name something other than a declared routine.
                && name.starts_with(|c: char| c.is_ascii_alphabetic() || c == '_')
                && name.chars().all(|c| c.is_ascii_alphanumeric() || matches!(c, '_' | '-' | '\''))
            {
                // `.&splice(...)` names a routine, never the list method: for the
                // names the parser keeps apart when a program declares or imports
                // one (`splice`, `push`, `say`, ...) it is the same
                // `UserRoutineCall` the written-out `splice($x, ...)` becomes.
                let call = if matches!(
                    name.as_str(),
                    "push"
                        | "pop"
                        | "shift"
                        | "unshift"
                        | "append"
                        | "prepend"
                        | "splice"
                        | "caller"
                        | "say"
                        | "put"
                        | "print"
                        | "note"
                        | "die"
                        | "fail"
                ) {
                    Expr::UserRoutineCall {
                        name: Symbol::intern(name),
                        args: call_args,
                        listop: false,
                    }
                } else {
                    Expr::Call {
                        name: Symbol::intern(name),
                        args: call_args,
                        listop: false,
                    }
                };
                self.compile_expr(&call);
                return;
            }
            self.compile_expr(&Expr::CallOn {
                target: Box::new(name_expr.clone()),
                args: call_args,
            });
            return;
        }
        // `self."$name"(...)` mutates through `self` exactly as `self.name(...)`
        // does (a literal name compiles on the BareWord `self` as a variable
        // target), so a mutator on a `Hash`/`Array` subclass's storage reaches
        // its writeback.
        // Any other bare word (a type name: `List."$m"(1)`) takes the mutating
        // entry too, as the literal spelling does (`compile_expr_method_on_var`),
        // so a mutator refuses a type object the same way (#13888).
        let target_var_name = match target {
            Expr::BareWord(n) => Some(self.sigilless_storage_key(n)),
            other => other.container_var_key(),
        };
        // A dynamic name may be a vivifying one, so a subscript receiver is
        // compiled as a location chain (see `compile_expr_method_generic`).
        if let Expr::Index {
            target: index_target,
            index,
            is_positional,
            ..
        } = target
            && self.vivifying_chain_root_supported(index_target)
        {
            self.compile_vivifying_receiver_base(index_target);
            self.compile_subscript_index(index);
            self.note_subscript_key(index, *is_positional);
            self.code.emit(OpCode::Index {
                is_positional: *is_positional,
            });
        } else {
            self.compile_expr(target);
        }
        // The subscript-receiver producer applies to the dynamic spelling too:
        // the method name is a runtime value, so rawness is even less knowable
        // here than for a literal name.
        self.mark_trailing_index_as_invocant_ref(target, true, false, false);
        self.compile_expr(name_expr);
        let arity = args.len() as u32;
        // ADR-0054 S3: bake `|EXPR` positions before compiling the args
        // themselves, matching `compile_expr_method_on_var`/`_generic`.
        let arg_sources_idx = self.add_typed_arg_sources_constant(args);
        self.expect_late_writes_in(args);
        let positional_indices = Self::arg_positional_indices(args);
        for (i, arg) in args.iter().enumerate() {
            self.compile_dynamic_method_arg(positional_indices[i], i as u32, arg);
        }
        self.reread_late_written_args(None, args, &[]);
        let modifier_idx =
            modifier.map(|m| self.code.add_unshared_constant(Value::str(m.to_string())));
        if let Some(var_name) = target_var_name {
            let target_slot = self.local_map.get(&var_name).copied();
            let target_name_idx = self.variable_name_constant(&var_name);
            self.note_coercion_receiver(None, args, target);
            self.code.emit(OpCode::CallMethodDynamicMut {
                arity,
                target_name_idx,
                target_slot,
                modifier_idx,
                quoted,
                arg_sources_idx,
            });
        } else {
            self.note_coercion_receiver(None, args, target);
            self.code.emit(OpCode::CallMethodDynamic {
                arity,
                modifier_idx,
                quoted,
                arg_sources_idx,
            });
        }
        self.mark_bare_args_site_of_unknown_callee(args);
    }

    /// Compile hyper method call: target>>.method(args)
    pub(super) fn compile_expr_hyper_method(
        &mut self,
        target: &Expr,
        name: &Symbol,
        args: &[Expr],
        modifier: &Option<char>,
        quoted: bool,
    ) {
        let resolved = name.resolve();
        if args.is_empty()
            && modifier.is_none()
            && matches!(resolved.as_str(), "postfix:<++>" | "postfix:<-->")
            && matches!(
                target.peel_parens(),
                Expr::Index { .. } | Expr::MultiDimIndex { .. }
            )
        {
            self.compile_hyper_step_of_subscript(target.peel_parens(), *name);
            return;
        }
        // `($c ?? @a[0, 1] !! @b)>>++` steps the branch it chooses.
        if args.is_empty()
            && modifier.is_none()
            && matches!(resolved.as_str(), "postfix:<++>" | "postfix:<-->")
            && let Expr::Ternary {
                cond,
                then_expr,
                else_expr,
            } = target.peel_parens()
        {
            let step = |branch: &Expr| {
                Box::new(Expr::HyperMethodCall {
                    target: Box::new(branch.clone()),
                    name: *name,
                    args: Vec::new(),
                    modifier: None,
                    quoted,
                })
            };
            self.compile_expr(&Expr::Ternary {
                cond: cond.clone(),
                then_expr: step(then_expr),
                else_expr: step(else_expr),
            });
            return;
        }
        let cells = resolved
            .contains("fix:<")
            .then(|| self.core_list_cells(target, super::list_item_cells::containers_source))
            .flatten();
        let target = cells.as_ref().unwrap_or(target);
        // `$s<a b>».push(1)` creates the elements that do not exist.
        if !crate::compile_shared::vivifies_undefined_receiver(name.as_str())
            || !self.emit_slice_locations(target)
        {
            self.compile_expr(target);
            self.mark_trailing_slip_as_cells(target);
        }
        let arity = args.len() as u32;
        // ADR-0054 S3: bake `|EXPR` positions before compiling the args
        // themselves, matching the scalar `CallMethod`/`CallMethodMut` sites.
        let arg_sources_idx = self.add_typed_arg_sources_constant(args);
        self.expect_late_writes_in(args);
        let name_idx = self.add_method_name_constant(name, args);
        self.compile_hyper_method_args(&crate::opcode::RwArgCallee::HyperMethod { name_idx }, args);
        self.reread_late_written_args(None, args, &[]);
        let modifier_idx =
            modifier.map(|m| self.code.add_unshared_constant(Value::str(m.to_string())));
        // For a plain `@`/`%` variable target, record its name so a mutating
        // hyper (`@a>>++`) writes back precisely to that binding rather than to
        // every Arc-identity-sharing binding (which corrupts COW copies like
        // `my @x = @a`).
        let target_var = match target {
            Expr::ArrayVar(n) => Some(format!("@{}", n)),
            Expr::HashVar(n) => Some(format!("%{}", n)),
            // A scalar holding a QuantHash (`$b>>--`, `$b := <...>.BagHash`) also
            // needs its name for precise weight writeback. The `@`/`%` writeback
            // paths below are sigil-guarded so a bare scalar name only drives the
            // QuantHash postfix path, leaving Array/Hash behavior unchanged.
            Expr::Var(n) => Some(n.to_string()),
            _ => None,
        }
        .map(|name| HyperTargetVar {
            slot: self.local_map.get(&name).copied(),
            name_idx: self.code.add_constant(Value::str(name)),
        });
        self.note_hyper_coercion_receiver(name.resolve().as_ref(), args, target);
        self.code.emit(OpCode::HyperMethodCall {
            name_idx,
            arity,
            modifier_idx,
            quoted,
            target_var,
            arg_sources_idx,
        });
        self.mark_bare_args_site_of_unknown_callee(args);
    }

    /// The binding of what `source` answers, containers kept, to a sigilless
    /// variable of a name that begins with `prefix`, and the term that reads it.
    // Cost: O(n), n = nodes of `source`.
    fn hidden_term(&self, prefix: &str, source: &Expr) -> (Stmt, Expr) {
        // No program can spell the name: a digit follows the hyphen. A name
        // that starts with `__` would not alias the containers.
        let tmp = format!("{prefix}-{}", self.code.constants.len());
        let bind = Stmt::VarDecl {
            marks: crate::ast::var_marks::VarMarks {
                sigilless_decl: true,
                bound: true,
                term: crate::ast::var_marks::TermMark::Bound,
                ..Default::default()
            },
            anonymous: false,
            name: tmp.clone(),
            expr: source.clone(),
            type_constraint: None,
            is_state: false,
            is_our: false,
            is_dynamic: false,
            is_export: false,
            export_tags: Vec::new(),
            custom_traits: Vec::new(),
            has_initializer: true,
            constant: None,
            bind: None,
            where_constraint: None,
        };
        (
            crate::ast::var_marks::bind_group(vec![bind]),
            Expr::BareWord(tmp),
        )
    }

    /// Compile the binding of [`Self::hidden_term`]; answers the term.
    // Cost: O(n), n = nodes of `source`.
    pub(super) fn bind_hidden_term(&mut self, prefix: &str, source: &Expr) -> Expr {
        let (bind, term) = self.hidden_term(prefix, source);
        self.compile_stmt(&bind);
        term
    }

    /// `%h<a b c>»++`, `@a[f]»--`: bind what the subscript names to a
    /// sigilless temporary, which keeps the elements' containers and evaluates
    /// the subscript once, and step that.
    // Cost: O(n), n = nodes of `target`.
    fn compile_hyper_step_of_subscript(&mut self, target: &Expr, step: Symbol) {
        let (bind, tmp) = self.hidden_term("hyper-step-src", target);
        let stepped = Expr::HyperMethodCall {
            target: Box::new(tmp),
            name: step,
            args: Vec::new(),
            modifier: None,
            quoted: false,
        };
        self.compile_expr(&Expr::desugar_block(vec![bind, Stmt::Expr(stepped)]));
    }

    /// Compile hyper method call with dynamic name.
    pub(super) fn compile_expr_hyper_method_dynamic(
        &mut self,
        target: &Expr,
        name_expr: &Expr,
        args: &[Expr],
        modifier: &Option<char>,
    ) {
        // `@a[0, 1]>>.&{ $_++ }` writes the elements the slice names.
        let may_write = matches!(name_expr, Expr::CodeVar(_) | Expr::Var(_))
            || super::list_item_cells::block_writes_items(name_expr);
        let kept = may_write
            .then(|| super::list_item_cells::keeping_slices(target))
            .flatten();
        self.compile_expr(kept.as_ref().unwrap_or(target));
        self.compile_expr(name_expr);
        let arity = args.len() as u32;
        // ADR-0054 S3: bake `|EXPR` positions before compiling the args
        // themselves, matching the scalar `CallMethod`/`CallMethodMut` sites.
        let arg_sources_idx = self.add_typed_arg_sources_constant(args);
        self.expect_late_writes_in(args);
        self.compile_hyper_method_args(&crate::opcode::RwArgCallee::HyperDynamicMethod, args);
        self.reread_late_written_args(None, args, &[]);
        let modifier_idx =
            modifier.map(|m| self.code.add_unshared_constant(Value::str(m.to_string())));
        self.code.emit(OpCode::HyperMethodCallDynamic {
            arity,
            modifier_idx,
            arg_sources_idx,
        });
        self.mark_bare_args_site_of_unknown_callee(args);
    }
}

/// Whether a dimension of a multi-dimensional subscript is written as a slice:
/// `*`, a list or a range.
// Cost: O(1).
fn is_slice_dimension(dimension: &Expr) -> bool {
    match dimension.peel_parens() {
        Expr::Whatever | Expr::ArrayLiteral(_) | Expr::ArrayVar(_) => true,
        Expr::Binary { op, .. } => matches!(
            op,
            crate::token_kind::TokenKind::DotDot
                | crate::token_kind::TokenKind::DotDotCaret
                | crate::token_kind::TokenKind::CaretDotDot
                | crate::token_kind::TokenKind::CaretDotDotCaret
        ),
        _ => false,
    }
}

/// Whether `target` is the type term `name`, written as it is or as the
/// `CORE::` pin a nested `my` type of that name makes of it.
// Cost: O(1).
fn is_core_type_term(target: &Expr, name: &str) -> bool {
    matches!(target, Expr::BareWord(word) if word.strip_prefix("CORE::").unwrap_or(word) == name)
}
