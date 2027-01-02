use super::list_assign_slices::{
    Takes, declared_variable, flatten_variable_lists, is_aggregate, is_list_assign_target,
    is_variable_list, split_saves, target_width,
};
use super::*;
use crate::lvalue_call::LvalueCallForm;
use crate::opcode::ListAssignStep;
use crate::opcode::compound_store_sites::CompoundStore;
use crate::symbol::Symbol;

impl Compiler {
    /// An ordinary call of the routine `name`: its arguments, then `CallFunc`.
    // Cost: O(n), n = AST nodes of the arguments.
    fn emit_plain_call(&mut self, name: &Symbol, args: &[Expr]) {
        let arg_sources_idx = self.add_arg_sources_constant(args);
        self.expect_late_writes_in(args);
        for arg in args {
            self.note_slip_argument(arg);
            self.compile_expr(arg);
        }
        let operands: Vec<&Expr> = args.iter().collect();
        self.reread_late_written_operands(&operands, |c, arg, _| c.compile_expr(arg));
        let name_idx = self.code.add_constant(Value::str(name.resolve()));
        let static_arg_types = self.static_arg_types(*name, args);
        self.code.emit(OpCode::CallFunc {
            name_idx,
            arity: args.len() as u32,
            arg_sources_idx,
            literal_native_args: self.literal_native_args_mask(name, args),
            static_arg_types,
        });
    }

    /// Emit an assignment store to a named lvalue (value already on the stack).
    /// Under the §1.4 shadow-slot gate (`MUTSU_SHADOW_SLOTS`), prefers the
    /// compile-time-baked `AssignExprLocal(slot)` when the name resolves to a local
    /// — mirroring the general assignment path in `compile_expr_assign` — so a
    /// shadowing inner-block `my $x` writes to its own slot instead of the by-name
    /// `AssignExpr` resolving to the outer (first) `code.locals` slot (docs/archive/analysis-2026-09.md
    /// §1.4). Used by the `undefine($scalar)` rewrite (`roast/S32-scalar/defined.t`
    /// #31) and the list-assignment / lvalue target stores (`($a, $b) = …`,
    /// `roast/S03-operators/assign.t`). `name` is the full sigil'd local key (`$x`
    /// stored bare as `x`, `@a`, `%h`).
    ///
    /// Gated: with shadow slots OFF (the default / CI build) it emits the original
    /// by-name `AssignExpr(name)` verbatim, so the compiled bytecode is byte-
    /// identical to before this campaign. This matters because `AssignExprLocal`
    /// and `AssignExpr` are NOT fully interchangeable for `@`/`%` targets (the
    /// name-based op runs an extra attribute-cell mirror and container-identity
    /// path that a circular `.raku.EVAL` roundtrip relies on —
    /// `roast/S32-array/perl.t` #7). Keeping the default path on `AssignExpr`
    /// avoids that divergence; the baked slot is only needed when shadows are live.
    /// Emit `WrapVarRef` for the variable `name` (bare, as stored in
    /// `code.locals`), recording the local slot the name resolves to at this
    /// site so runtime cell capture (`capture_var_cell_inner`) targets the
    /// binding actually in scope — a by-name slot search would pick the LAST
    /// same-named slot, i.e. an inner shadow's slot (`{ my $x }` after/inside
    /// the site), and box that dead slot's stale value into the shared cell.
    /// The plain scalar-lexical name an expression *denotes the container of*,
    /// for the container-capturing sites (List literal element, fat-arrow Pair
    /// value, Capture item).
    ///
    /// `$x` denotes its own container, and so does `$x.item`: Raku's
    /// `method item(Mu \SELF:) is raw { SELF }` hands the invocant's container
    /// straight back (`$x.item =:= $x` is `True`), so `.item` only stops list
    /// flattening — it never copies. Compiling `$x.item` as an ordinary method
    /// call lost that, because the invocant is decontainerized before the
    /// native method sees it, so `($a.item, $b.item)` snapshotted `$a`/`$b`
    /// where raku aliases them (traps.rakudoc's Fibonacci "trap").
    pub(super) fn scalar_container_alias_name(expr: &Expr) -> Option<&str> {
        match expr {
            Expr::Var(name) if !name.contains("::") => Some(name),
            Expr::MethodCall {
                target,
                name,
                args,
                modifier: None,
                ..
            } if *name == crate::sym!("item") && args.is_empty() => match target.as_ref() {
                Expr::Var(n) if !n.contains("::") => Some(n),
                _ => None,
            },
            _ => None,
        }
    }

    /// The key (`&c`) of the code variable `expr` names, for the sites that
    /// take its container. `None` for the name of a routine and for a readonly
    /// parameter, which are values.
    // Cost: O(n), n = name length plus parentheses.
    pub(super) fn code_variable_key(&self, expr: &Expr) -> Option<String> {
        let Expr::CodeVar(name) = expr.peel_parens() else {
            return None;
        };
        let key = format!("&{name}");
        (!key.contains("::")
            && !self.code_name_is_routine(&key)
            && !self.is_readonly_scalar_param(&key))
        .then_some(key)
    }

    /// The variable or the single element whose container `$x.item`,
    /// `item($x)` or `$($x)` answers (#23831), for the sites that bind to the
    /// container, step it or assign to it. `None` for any other expression,
    /// and for a list or a slice, which `item` puts into a container of its own.
    // Cost: O(n), n = wrappers around the variable or element.
    pub(super) fn container_behind_item(expr: &Expr) -> Option<&Expr> {
        let mut inner = expr.peel_parens();
        let mut itemized = false;
        loop {
            let next = match inner {
                Expr::MethodCall {
                    target,
                    name,
                    args,
                    modifier: None,
                    ..
                } if *name == crate::sym!("item") && args.is_empty() => target.as_ref(),
                Expr::Call { name, args, .. } if *name == crate::sym!("item") => {
                    match args.as_slice() {
                        [arg] => arg,
                        _ => return None,
                    }
                }
                Expr::Itemize(item)
                | Expr::Contextualizer {
                    kind: crate::ast::ContextKind::Item,
                    inner: item,
                } => item,
                Expr::Var(_) => return itemized.then_some(inner),
                Expr::Index { index, .. } => {
                    return (itemized && !Self::index_expr_is_slice(index)).then_some(inner);
                }
                _ => return None,
            };
            inner = next.peel_parens();
            itemized = true;
        }
    }

    /// The scalar variable a plain assignment `($var = v)` (or the anonymous
    /// `($ = v)`) writes, whose container the assignment evaluates to. Not a
    /// bind, an `@`/`%`/`&` target or a package-qualified name.
    // Cost: O(g), g = grouping parens around the assignment.
    pub(super) fn scalar_assign_container_name(expr: &Expr) -> Option<&str> {
        match super::topic_choice::peel_grouped(expr) {
            Expr::AssignExpr {
                name,
                is_bind: false,
                ..
            } if !name.starts_with(['@', '%', '&']) && !name.contains("::") => Some(name),
            _ => None,
        }
    }

    /// The variable whose container `arg` hands a parameter that binds it
    /// raw: `$v`, `my $v = 3`, `$v = 3`, or a sigilless name.
    // Cost: O(g + t), g = grouping parens, t = custom traits of a declaration.
    pub(super) fn raw_arg_container_name(&self, arg: &Expr) -> Option<String> {
        let arg = arg.peel_parens();
        match arg {
            Expr::Var(name) => (!name.contains("::")).then(|| name.clone()),
            _ => self
                .scalar_decl_container_name(arg)
                .or_else(|| Self::scalar_assign_container_name(arg))
                .map(str::to_string)
                .or_else(|| self.sigilless_arg_name(arg)),
        }
    }

    /// The storage name of the sigilless variable `arg` is.
    // Cost: O(1).
    pub(super) fn sigilless_arg_name(&self, arg: &Expr) -> Option<String> {
        match arg {
            Expr::BareWord(name) if self.sigilless_locals.contains(name.as_str()) => {
                Some(self.sigilless_storage_key(name))
            }
            _ => None,
        }
    }

    /// The variable an expression-position `my $x = v` declares, when the
    /// declaration's value is that variable's Scalar container: a plain,
    /// named, non-constant, non-native `$` scalar assigned (not bound) by `my`,
    /// or one of `state`, named or not. A
    /// statement list `(my $s = 0; $s = 5; 1)` holds `$s` itself, so the
    /// later write shows through the first element (#18230). `my $x += v` is
    /// that variable's container as well.
    // Cost: O(t), t = custom traits of the declaration.
    pub(super) fn scalar_decl_container_name<'e>(&self, expr: &'e Expr) -> Option<&'e str> {
        let Expr::DoStmt(stmt) = expr else {
            return None;
        };
        match crate::ast::decl_compound_assign::declared(stmt).unwrap_or(stmt) {
            Stmt::VarDecl {
                name,
                is_state,
                is_our: false,
                is_dynamic: false,
                constant: None,
                bind: None,
                type_constraint,
                custom_traits,
                ..
            } if Self::only_default_traits(custom_traits)
                && (custom_traits.is_empty() || !is_state)
                // A native (`my int $x`) has no Scalar to hold.
                && type_constraint
                    .as_deref()
                    .is_none_or(|tc| !self.is_native_type_constraint(tc))
                && !name.starts_with(['@', '%', '&', '!', '.', '*', '?'])
                && !name.contains("::")
                && !crate::with_desugar::is_tmp_name(name) =>
            {
                Some(name)
            }
            _ => None,
        }
    }

    /// ADR-0067, the E6 producer: does this `__mutsu_assign_method_lvalue` call
    /// have an INVOCANT that must arrive as the attribute's container rather
    /// than as a copy of its value?
    ///
    /// `class C { has $.v is rw }; $c.v.snitch = 9` writes `9` into `$c.v` in
    /// raku, because `.snitch` binds its invocant raw and `$c.v` names the
    /// attribute's Scalar. mutsu's producer for that container already exists —
    /// `MarkAccessorRefContext`, which is what makes `my $x := $c.v; $x = 9`
    /// write through — it was simply never emitted before an lvalue invocant.
    ///
    /// Unlike slice 3a's runtime gate, this cannot ask whether the *callee*
    /// binds its invocant raw: `$a.snitch`'s callee depends on `$a`'s runtime
    /// type and, for the dynamic spellings, on a runtime method-name string. So
    /// the emission is decided by the *invocant's* shape alone. Two things keep
    /// it narrow anyway. The marker's only consumer, `try_fast_accessor_read`,
    /// hands back a container just for a zero-argument read of a **public
    /// `is rw` scalar** attribute accessor and ignores the flag entirely
    /// otherwise — so every other invocant shape behaves exactly as before, and
    /// a program with no such accessor at all compiles to bytecode that differs
    /// only by this one marker. And the op emitted is the *gated*
    /// `MarkLvalueInvocantRefContext`, which carries the OUTER method's name
    /// (below) so the VM can decline the flag outright when no callee of that
    /// name could be raw — see that opcode's doc comment.
    ///
    /// A `ContainerRef` invocant is then absorbed by the chokepoint slice 3a
    /// installed in `assign_method_lvalue_with_values`, which decontainerizes
    /// as soon as the raw-invocant branch declines — so the ~40 `Instance` /
    /// `Array` / `Hash` branches below it keep seeing exactly what they saw.
    ///
    /// Restricted to an argument-less, unmodified, unquoted method call because
    /// that is precisely what `try_fast_accessor_read` accepts; marking any
    /// other spelling would be inert, and saying so here keeps the compile-side
    /// intent readable rather than leaning on a distant runtime bail-out.
    ///
    /// Answers `None` when no marker is wanted. `Some(name)` carries the OUTER
    /// method's name for the VM's gate — `Some(None)` when that name is only
    /// computed at run time (`$c.v."$name"() = 9`), which the gate must let
    /// through.
    fn lvalue_invocant_wants_accessor_ref(name: Symbol, args: &[Expr]) -> Option<Option<String>> {
        let Some(crate::lvalue_call::LvalueCall::AssignMethod(call)) =
            crate::lvalue_call::classify(name.as_str(), args)
        else {
            return None;
        };
        if !matches!(
            call.invocant,
            Expr::MethodCall {
                args: invocant_args,
                modifier: None,
                quoted: false,
                ..
            } if invocant_args.is_empty()
        ) {
            return None;
        }
        Some(match call.method {
            Expr::Literal(lit) => match lit.view() {
                crate::ast::LitView::Str(s) => Some(s.to_string()),
                _ => None,
            },
            _ => None,
        })
    }

    /// The real callee whose argument list is the list literal about to be
    /// compiled as argument `i`, for ADR-0067's argument producer.
    ///
    /// `f($c.v) = 9` is not compiled as a call to `f` at all: the parser
    /// rewrites it into `__mutsu_assign_named_sub_lvalue("f", [ARGS], value)`,
    /// which resolves `f` at run time (it may be declared after its use site).
    /// So the generic argument loop sees the helper's own signature, and the
    /// arguments that must produce containers sit one level down inside a list
    /// literal. The helper has the routine name at argument 0 and the argument
    /// list at argument 1.
    fn relayed_rw_arg_callee(name: Symbol, args: &[Expr], i: usize) -> Option<String> {
        if i != 1 {
            return None;
        }
        let call = match crate::lvalue_call::classify(name.as_str(), args)? {
            crate::lvalue_call::LvalueCall::AssignNamedSub(call) => call,
            _ => return None,
        };
        if !matches!(call.call_args, Expr::ArrayLiteral(_)) {
            return None;
        }
        match call.routine {
            Expr::Literal(lit) => lit.as_str().map(|s| s.to_string()),
            _ => None,
        }
    }

    /// Put the site of an assigned `EVAL` before the op that makes the call.
    // Cost: O(1).
    fn emit_assigned_eval_site(&mut self) {
        if let Some(scope) = self.assigned_eval_scope.take() {
            self.code.emit(OpCode::EvalSite(scope));
        }
    }

    /// The scope of the `EVAL` that `form(args)` assigns to the answer of:
    /// `EVAL($code) = 5`, `$code.EVAL = 5`.
    // Cost: O(1), or as `note_eval_scope_names` for such an assignment.
    pub(super) fn note_assigned_eval(&mut self, form: &str, args: &[Expr]) -> Option<u32> {
        let routine = match crate::lvalue_call::classify(form, args)? {
            crate::lvalue_call::LvalueCall::AssignNamedSub(call) => call.routine,
            crate::lvalue_call::LvalueCall::AssignMethod(call) => call.method,
            _ => return None,
        };
        matches!(routine, Expr::Literal(name) if name.as_str() == Some("EVAL"))
            .then(|| self.note_eval_scope_names())
    }

    /// Emit [`OpCode::RunAssignedCall`] between the operands of the call on
    /// the left of an assignment and the assigned `value`, when evaluating
    /// `value` early or late can tell the two apart.
    // Cost: O(n), n = size of the call's arguments.
    fn emit_run_assigned_call(
        &mut self,
        form: LvalueCallForm,
        name: Symbol,
        args: &[Expr],
        value: &Expr,
    ) {
        if Self::call_order_shows(form, value) {
            self.emit_assigned_eval_site();
            self.code.emit(OpCode::RunAssignedCall(form));
            self.mark_assigned_call_site(name, args);
        }
    }

    /// After the call of `$element.method = v`, with the element's value from
    /// before it and the result on the stack: leave the result, and jump (the
    /// returned instruction, to be patched) when the temporary `target` still
    /// names the same object, so that nothing has to be stored in the element
    /// and its subscript is not evaluated a second time.
    // Cost: O(n), n = length of the temporary's name.
    fn emit_unless_element_replaced(&mut self, target: u32) -> usize {
        self.emit_read_by_name(target);
        self.code.emit(OpCode::ElementReplaced);
        self.code.emit(OpCode::JumpIfFalse(0))
    }

    /// Record on the instruction just emitted, which makes the call on the left
    /// of the assignment `name(args)`, what is known of that call's arguments.
    // Cost: O(n), n = size of the call's arguments.
    fn mark_assigned_call_site(&mut self, name: Symbol, args: &[Expr]) {
        if let Some(call_args) = crate::lvalue_call::assigned_call_args(name.as_str(), args) {
            self.mark_bare_args_site(call_args);
        }
    }

    /// For the assignment `name(args)`: its form and the position of the
    /// assigned value, when the call on the left must run before the value is
    /// evaluated.
    // Cost: O(1).
    fn call_run_before_value(name: Symbol, args: &[Expr]) -> Option<(LvalueCallForm, usize)> {
        use crate::lvalue_call::LvalueCall;
        let (form, value) = match crate::lvalue_call::classify(name.as_str(), args)? {
            LvalueCall::AssignMethod(_) => (
                LvalueCallForm::AssignMethod,
                crate::lvalue_call::ASSIGN_METHOD_VALUE_ARG_INDEX,
            ),
            LvalueCall::AssignNamedSub(_) => (LvalueCallForm::AssignNamedSub, 2),
            _ => return None,
        };
        Self::call_order_shows(form, args.get(value)?).then_some((form, value))
    }

    /// Whether a program can tell if `value` was evaluated before or after
    /// the call it is assigned through. A method's call is an attribute's
    /// accessor most of the time, so a plain variable assigned through one is
    /// read first (`$obj.attr = $v` stays one step).
    // Cost: O(1).
    fn call_order_shows(form: LvalueCallForm, value: &Expr) -> bool {
        match form {
            LvalueCallForm::AssignMethod => !Self::cannot_write_variables(value),
            _ => !matches!(value, Expr::Literal(_)),
        }
    }

    /// The bracketed `args` of a method call that is assigned to: a named
    /// argument stays one.
    // Cost: O(n), n = AST nodes of `args`.
    fn compile_assigned_method_args(&mut self, args: &Expr) {
        self.pending_named_arg_list = true;
        self.compile_expr(args);
        self.pending_named_arg_list = false;
    }

    /// Whether argument `i` of the call `name(args)` is the list literal
    /// carrying the real callee's arguments in a parser-rewritten lvalue call
    /// (`__mutsu_assign_method_lvalue`, `__mutsu_assign_named_sub_lvalue`).
    // Cost: O(1).
    fn is_lvalue_call_arg_list(name: Symbol, args: &[Expr], i: usize) -> bool {
        if !matches!(args.get(i), Some(Expr::ArrayLiteral(_))) {
            return false;
        }
        let carrier = match crate::lvalue_call::classify(name.as_str(), args) {
            Some(crate::lvalue_call::LvalueCall::AssignMethod(call)) => call.method_args,
            Some(crate::lvalue_call::LvalueCall::AssignNamedSub(call)) => call.call_args,
            _ => return false,
        };
        matches!(carrier, Expr::ArrayLiteral(_)) && std::ptr::eq(carrier, &args[i])
    }

    pub(super) fn emit_wrap_var_ref(&mut self, name: &str) {
        if Self::is_dot_twigil_scalar(name) {
            // `$.w` is `$(self.w)`: no variable, but the container of an
            // `is rw` attribute.
            let attr = self.code.add_constant(Value::str(name[1..].to_string()));
            self.code.emit(OpCode::PublicRwAttrContainerRef(attr));
            return;
        }
        let name_idx = self
            .code
            .add_constant(Value::str(self.slot_spelling(name).into_owned()));
        let slot = self.local_map.get(name).copied().unwrap_or(u32::MAX);
        self.register_container_ref_capture_if_free(name);
        self.code.emit(OpCode::wrap_var_ref(name_idx, slot));
    }

    /// Emit [`OpCode::ListOfVariable`] for the variable `name`, whose value is
    /// on the stack.
    // Cost: O(1).
    pub(super) fn emit_list_of_variable(&mut self, name: &str) {
        let name_idx = self
            .code
            .add_constant(Value::str(self.slot_spelling(name).into_owned()));
        let slot = self.local_map.get(name).copied().unwrap_or(u32::MAX);
        self.register_container_ref_capture_if_free(name);
        self.code.emit(OpCode::ListOfVariable { name_idx, slot });
    }

    /// ADR-0032 D1's container-capture-edge registration, factored out of
    /// [`Self::emit_wrap_var_ref`] so a consumer that reads its target through
    /// a *different* op (not `WrapVarRef`) can still opt into the same
    /// decl-site boxing guarantee. `.VAR`'s target (`compile_expr_method_on_var`)
    /// is the motivating case: it reads via a plain `compile_expr`, but its
    /// reflection identity (ADR-0057) needs the SAME "this name, if free, gets
    /// a shared cell at its declaration" guarantee `WrapVarRef` sites get.
    ///
    /// Record the container-capture edge where it is emitted, not by a
    /// fragile after-the-fact peephole scan. When `name` is not a local of
    /// THIS emitting frame, the value is a captured/outer scalar read through
    /// the closure env — exactly the shape `exec_wrap_var_ref_op` needs to
    /// recover the raw cell for instead of the already-dereferenced stack
    /// value. This one rule covers every WrapVarRef consumer (MakePair,
    /// MakeNamedArg, MakeCapture, MakeArray, Pair.new, rw-arg / `:=` paths)
    /// because they all funnel through this emitter, and it generalizes from
    /// "reader is a directly nested named sub" (the old mechanism) to "any
    /// nested compiled code" (pointy block, anon sub, bare block, class
    /// method). Restricted to plain `$`-sigil lexical names
    /// (`is_plain_lexical_name` excludes `@`/`%`/`&`/twigil/dynamic/attribute
    /// names) — broader `@`/`%` decl-site boxing regressed ~12 files through
    /// decont leaks (docs/captured-outer-cell-sharing.md §7.1d).
    pub(super) fn register_container_ref_capture_if_free(&mut self, name: &str) {
        let slot = self.local_map.get(name).copied().unwrap_or(u32::MAX);
        let names_variable = match name.strip_prefix('&') {
            // `my $r := &c`, where `&c` is no routine.
            Some(bare) => {
                Self::is_plain_lexical_name(bare)
                    && !self.code_name_is_routine(name)
                    && !self.is_readonly_scalar_param(name)
            }
            None => Self::is_plain_lexical_name(name),
        };
        if slot == u32::MAX && names_variable {
            let sym = Symbol::intern(name);
            if !self.code.container_ref_capture_syms.contains(&sym) {
                self.code.container_ref_capture_syms.push(sym);
            }
            self.code.deferred_root_syms.retain(|s| *s != sym);
        }
    }

    /// [`Self::register_container_ref_capture_if_free`] for a read that needs
    /// the container only while the variable holds nothing yet
    /// (`GetGlobalDeferred`): the name's other reads stay upvalue reads.
    // Cost: O(c), c = captured raw containers.
    pub(super) fn register_deferred_root_if_free(&mut self, name: &str) {
        let sym = Symbol::intern(name);
        let known = self.code.container_ref_capture_syms.contains(&sym);
        if !known {
            self.register_container_ref_capture_if_free(name);
            if self.code.container_ref_capture_syms.contains(&sym) {
                self.code.deferred_root_syms.push(sym);
            }
        }
    }

    /// [`Self::emit_wrap_var_ref`] WITHOUT ADR-0032 D1's container-capture-
    /// edge registration. Used for a `WrapVarRef` site that exists purely to
    /// tag a call argument's SHAPE for `is rw`/`:=` signature matching (a
    /// bareword type/package/constant name passed positionally, e.g. the
    /// `Pair` in `isa-ok($pair, Pair)`, or an anonymous-scalar-assignment
    /// temp, `$ = value`) — it is not a read of a genuine declared lexical,
    /// so it must NOT be treated as a container-capture edge. Registering it
    /// anyway created a false decl-site boxing request for any LATER,
    /// unrelated `my` sharing that bareword's spelling as a variable name
    /// (`roast/S02-types/pair.t`: `isa-ok($pair, Pair)` inside a nested named
    /// sub bubbled a bogus request keyed on the string "Pair" — harmless
    /// there, but a bareword can coincide with a real variable name like
    /// "pair" was coincidentally close to — the general risk this guards
    /// against is any non-variable bareword masquerading as a capture).
    /// `@`/`%`/`&`-sigiled sources are separately excluded by
    /// `is_plain_lexical_name` already; this covers the sigil-less cases
    /// `is_plain_lexical_name` cannot distinguish from a real scalar name.
    pub(super) fn emit_wrap_var_ref_arg_tag(&mut self, name: &str) {
        let name_idx = self
            .code
            .add_constant(Value::str(self.slot_spelling(name).into_owned()));
        let slot = self.local_map.get(name).copied().unwrap_or(u32::MAX);
        self.code.emit(OpCode::wrap_var_ref(name_idx, slot));
    }

    /// Whether a bareword term `name` reads a *variable* here -- a sigilless
    /// binding (`my \x`, a `\x` parameter, one from an enclosing scope), an
    /// in-scope `constant`, or any other name with a local slot -- rather than
    /// a type, package or term looked up through `GetBareWord`. Mirrors the
    /// `Expr::BareWord` arm of `compile_expr`, erring towards "variable" for
    /// every name that has a slot, so only a genuine package/term lookup
    /// answers `false`.
    pub(super) fn bareword_denotes_variable(&self, name: &str) -> bool {
        self.local_map.contains_key(name)
            || self.sigilless_locals.contains(name)
            || self.enclosing_sigilless.contains(name)
            || self.constant_vars_in_scope.contains(name)
            || self.compile_time_constant(name).is_some()
    }

    pub(super) fn emit_assign_local_or_name(&mut self, name: &str) {
        if shadow_slots_active()
            && let Some(&slot) = self.local_map.get(name)
        {
            self.code.emit(OpCode::AssignExprLocal(slot));
        } else {
            self.maybe_emit_dynamic_var_check(name);
            let name_idx = self.variable_name_constant(name);
            self.code.emit(OpCode::AssignExpr(name_idx, false));
        }
    }

    /// True when `expr` is a `key => value` named argument whose key is the
    /// literal string `key`.
    fn is_named_arg_key(expr: &Expr, key: &str) -> bool {
        matches!(expr, Expr::Binary { left, op, .. }
            if *op == crate::token_kind::TokenKind::FatArrow
                && matches!(left.as_ref(), Expr::Literal(l)
                    if matches!(l.view(), crate::ast::LitView::Str(s) if s == key)))
    }

    /// Whether the call `name(...)` converts to a type of a scope around this
    /// frame, which the bare word `name` is pinned to.
    // Cost: O(s), s = scope frames.
    fn calls_written_type(&self, name: &str) -> bool {
        // `K::f()` calls a routine of the type `K`, and no type has the name of
        // an operator (`postfix:<!>`).
        if name.ends_with('>') || crate::qualified::is_qualified_str(name) {
            return false;
        }
        self.written_enum_key(name).is_none() && self.written_type_word(name).is_some() && {
            let routine = format!("&{name}");
            !self
                .full_scope_chain()
                .iter()
                .any(|frame| frame.contains_key(&routine))
        }
    }

    pub(super) fn compile_expr_call(&mut self, name: &Symbol, args: &[Expr]) {
        if *name == crate::sym!(crate::ast::routine_trait::CONSTANT_TRAITS)
            && let [value, Expr::Literal(symbol), traits @ ..] = args
            && let Some(symbol) = symbol.as_str()
            && let (pairs, []) = traits.as_chunks::<2>()
            && let Some(entries) = pairs
                .iter()
                .map(|pair| match pair {
                    [Expr::Literal(key), argument] => Some((key.as_str()?, argument)),
                    _ => None,
                })
                .collect::<Option<Vec<_>>>()
        {
            self.compile_constant_traits(value, symbol, entries);
            return;
        }
        if self.calls_package_constant(*name) {
            let written = match args {
                [args @ .., last] if Self::is_callsite_line_marker(last) => args,
                _ => args,
            };
            self.compile_expr_call_on(&Expr::BareWord(name.resolve()), written);
            return;
        }
        self.fold_lexical_sub_free_vars(name);
        // `Str(1)` beside a `my enum Str`: the call converts to the type the
        // scope declares, not to the core one the name is built in for.
        // And `A(1)` in a routine converts to the `A` around the routine, not
        // to one of the block that calls it.
        if name
            .with_str(|name| self.shadowed_core_type_constraint(name))
            .is_some()
            || self.calls_written_type(name.as_str())
        {
            self.compile_expr_call_on(&Expr::BareWord(name.resolve().to_string()), args);
            return;
        }
        if let [operand] = args
            && *name == crate::sym!(super::reduction_named_args::SLIP_POSITIONALS)
        {
            self.compile_expr(operand);
            self.code.emit(OpCode::SlipPositionals);
            return;
        }
        if (*name == crate::sym!(crate::ast::subscript_adverb::SUBSCRIPT_ADVERB_FN)
            || *name == crate::sym!(crate::ast::subscript_adverb::SUBSCRIPT_NAMED_ADVERBS_FN))
            && let Some(marked) = self.subscript_adverb_args_with_markers(args)
        {
            self.compile_expr_call_inner(name, &marked, false);
            return;
        }
        if let Some(named) = self.named_sub_lvalue_with_target_var(name, args) {
            self.compile_expr_call_inner(name, &named, false);
            return;
        }
        if let Some(member) = self.written_package_member(name.as_str()) {
            self.compile_expr_call_inner(&Symbol::intern(&member), args, false);
            return;
        }
        self.compile_expr_call_inner(name, args, false);
    }

    /// The arguments of a `__mutsu_subscript_adverb` call plus the markers its
    /// site adds: `SUBSCRIPT_FATAL_MARKER` in a fatal scope, and the one that
    /// names the import-set chain of the call site, when a `use` around it may
    /// have imported the subscript's `postcircumfix` candidates. `None` when
    /// none can have (nothing to add).
    // Cost: O(a + c), a = arguments, c = enclosing `use`-blocks.
    fn subscript_adverb_args_with_markers(&mut self, args: &[Expr]) -> Option<Vec<Expr>> {
        let fatal = self.fatalize_active();
        if self.lexical_import_chain.is_empty() && !fatal {
            return None;
        }
        let is_positional = args.iter().skip(4).find_map(|a| match a {
            Expr::Literal(v) => match v.view() {
                crate::ast::LitView::Str(s) if s == crate::ast::SUBSCRIPT_POSITIONAL_MARKER => {
                    Some(true)
                }
                crate::ast::LitView::Str(s) if s == crate::ast::SUBSCRIPT_ASSOCIATIVE_MARKER => {
                    Some(false)
                }
                _ => None,
            },
            _ => None,
        });
        // A subscript with an adverb of a user's candidate spells its form in
        // the fourth argument (`named_adverb_call`).
        let is_positional = is_positional.or_else(|| match args.get(3) {
            Some(Expr::Literal(v)) => match v.view() {
                crate::ast::LitView::Str(s) if s.starts_with("[ ]") => Some(true),
                crate::ast::LitView::Str(s) if s.starts_with("{ }") => Some(false),
                _ => None,
            },
            _ => None,
        })?;
        let op = crate::lexical_builtin_op::postcircumfix_of_subscript(is_positional);
        let chain_idx = (!self.lexical_import_chain.is_empty())
            .then(|| self.lexical_import_chain_idx(Symbol::intern(op)))
            .flatten();
        let mut markers = Vec::new();
        if fatal && is_positional {
            markers.push(crate::ast::SUBSCRIPT_FATAL_MARKER.to_string());
        }
        if let Some(chain_idx) = chain_idx {
            markers.push(format!(
                "{}{chain_idx}",
                crate::ast::SUBSCRIPT_LEXICAL_CHAIN_MARKER
            ));
        }
        if markers.is_empty() {
            return None;
        }
        let mut marked = args.to_vec();
        marked.extend(
            markers
                .into_iter()
                .map(|marker| Expr::Literal(crate::ast::Literal::str(marker))),
        );
        Some(marked)
    }

    /// `substr-rw($t, ...) = v` / `subbuf-rw($b, ...) = v` reach the runtime as
    /// `__mutsu_assign_named_sub_lvalue("substr-rw", [ARGS], v)`, where the
    /// first argument is only a VALUE. The runtime used to find the variable to
    /// write back by scanning the env for an identical value, which picks any
    /// other variable holding an equal string (#9183). When that argument is
    /// written as a plain scalar variable, append its name as a fourth argument
    /// -- the same hint `__mutsu_assign_method_lvalue` carries for the method
    /// form (`$t.substr-rw(...) = v`).
    ///
    /// The variable's slot in this frame follows as a fifth argument
    /// (`u32::MAX` for a name that is no local here), so the VM can bind the
    /// variable's own container to the call (ADR-19693 D1) without guessing a
    /// slot by name, which a shadowed name would get wrong. `undefine($v) = x`
    /// carries both too: it is the same write into the first argument's
    /// container.
    // Cost: O(a), a = the call's arguments (copied once at compile time).
    fn named_sub_lvalue_with_target_var(&self, name: &Symbol, args: &[Expr]) -> Option<Vec<Expr>> {
        let Some(crate::lvalue_call::LvalueCall::AssignNamedSub(call)) =
            crate::lvalue_call::classify(name.as_str(), args)
        else {
            return None;
        };
        // (One that already carries its caller variable is left as it is.)
        if call.target_var.is_some() {
            return None;
        }
        let Expr::Literal(callee) = call.routine else {
            return None;
        };
        if !matches!(
            callee.as_str(),
            Some("substr-rw" | "subbuf-rw" | "undefine")
        ) {
            return None;
        }
        let Expr::ArrayLiteral(call_args) = call.call_args else {
            return None;
        };
        let Some(Expr::Var(var)) = call_args.first() else {
            return None;
        };
        let slot = self
            .local_map
            .get(var.as_str())
            .copied()
            .unwrap_or(u32::MAX);
        let mut named = args.to_vec();
        named.push(Expr::Literal(crate::ast::Literal::str(var.to_string())));
        named.push(Expr::Literal(crate::ast::Literal::int(i64::from(slot))));
        Some(named)
    }

    pub(super) fn compile_expr_user_routine_call(&mut self, name: &Symbol, args: &[Expr]) {
        self.fold_lexical_sub_free_vars(name);
        self.compile_expr_call_inner(name, args, true);
    }

    /// Raku treats a parameterized core aggregate used as a callable as its
    /// constructor (`Array[Int](1, 2)` is `Array[Int].new(1, 2)`). The parser
    /// represents that spelling as a call-on an indexed type expression.
    pub(super) fn is_parameterized_aggregate_type_expr(expr: &Expr) -> bool {
        let Expr::Index {
            target,
            index,
            is_positional: true,
            ..
        } = expr
        else {
            return false;
        };
        let Expr::BareWord(base) = target.as_ref() else {
            return false;
        };
        let has_type_args = match index.as_ref() {
            Expr::ArrayLiteral(args) => !args.is_empty(),
            _ => true,
        };
        has_type_args
            && matches!(
                base.as_str(),
                "Array" | "List" | "Positional" | "array" | "Hash" | "Map"
            )
    }

    // ast-walkers: allow -- code generation: emits ops while it descends, it asks no question
    pub(super) fn compile_expr_call_inner(
        &mut self,
        name: &Symbol,
        args: &[Expr],
        suppress_listop_rewrite: bool,
    ) {
        // nqp:: control-flow ops (`nqp::if`/`nqp::while`/`nqp::stmts`/...) are
        // special forms whose operands must not be eagerly evaluated as call
        // arguments — see nqp_forms.rs. The VALUE ops (`nqp::add_i`, ...) are
        // ordinary eager-operand primitives and compile to `OpCode::NqpOp`
        // right after, with the op resolved to a dense id here. Anything the
        // two decline (a named/`|EXPR` argument, an unregistered name) falls
        // through to the normal call path, which reaches the same dispatch
        // chain in runtime/nqp_ops.rs.
        if name.with_str(|n| n.starts_with(crate::symbol::NQP_OP_PREFIX))
            && name.with_str(|n| {
                self.try_compile_nqp_form(n, args) || self.try_compile_nqp_value_op(n, args)
            })
        {
            return;
        }
        // `WHAT(x)`, `DEFINITE(x)`, ...: the method call (mop_macro_call.rs).
        if !suppress_listop_rewrite && self.try_compile_mop_macro_call(name, args) {
            return;
        }
        // An atomic routine on an array/hash element (#11812): see
        // atomic_elem_forms.rs.
        if self.try_compile_atomic_elem_call(name, args) {
            return;
        }
        if self.try_compile_element_substr_rw(name, args) {
            return;
        }
        // `substr-rw($s, ...)` / `subbuf-rw($b, ...)` outside an assignment
        // return a Proxy whose FETCH/STORE read and write `$s` BY NAME, from a
        // routine the free-var analysis never sees -- so keep `$s` env-synced
        // like any other rw-arg sink, or the STORE of a later `$r = v` on a
        // bound `$r` reads a stale (undefined) `$s` (#9200).
        if crate::sym_in!(*name, "substr-rw" | "subbuf-rw")
            && let Some(Expr::Var(var_name)) = args.first()
        {
            self.note_atomic_env_sync_target(var_name, false);
        }
        let suppress_listop_rewrite = suppress_listop_rewrite || self.calls_own_call_form(*name);
        // `return-rw <expr>` must hand the CALLER a container, not a value:
        // `sub g(\c) is rw { return-rw c<a> }; g(%h) = 1` writes the element of
        // the caller's `%h`. Compile the operand in the same container-producing
        // mode a `:=` bind RHS uses (`scalar_bind_autovivify` + `bind_terminal`),
        // so a subscript yields the element's shared `ContainerRef` cell (or a
        // deferred `HashEntryRef` for a not-yet-existent key) instead of a
        // decontainerized read. The assignment site then writes through it (see
        // `assign_lvalue_container`). Non-subscript operands compile unchanged.
        //
        // EVERY operand is compiled this way, not just a lone one: `return-rw
        // $a, $b` hands back a List of the two containers (raku: `(h())[0] = 9`
        // writes `$a`), which is only possible if each operand produced its own
        // container. `builtin_return_rw` assembles them into the List.
        // An `ENTER` runs before the routine's code can return (#23768).
        if *name == crate::sym!("return-rw")
            && !suppress_listop_rewrite
            && self.in_routine_entry_phaser
        {
            for arg in args {
                self.compile_expr(arg);
                self.code.emit(OpCode::Pop);
            }
            self.code.emit(OpCode::LoadNil);
            self.code.emit(OpCode::ReturnFromNonRoutine(false, false));
            return;
        }
        // No routine encloses it: the refusal of `return`, once the operands ran.
        if *name == crate::sym!("return-rw")
            && !suppress_listop_rewrite
            && !self.return_is_routine()
            && (!self.return_lexically_in_routine() || self.eval_context_dead_routine)
        {
            for arg in args {
                self.compile_expr(arg);
                self.code.emit(OpCode::Pop);
            }
            self.code.emit(OpCode::LoadNil);
            self.code.emit(OpCode::ReturnFromNonRoutine(
                self.return_lexically_in_routine(),
                self.eval_context_dead_routine,
            ));
            return;
        }
        if *name == crate::sym!("return-rw") && !suppress_listop_rewrite && !args.is_empty() {
            for arg in args {
                self.compile_return_rw_arg(arg);
            }
            let arg_sources_idx = self.add_arg_sources_constant(args);
            let name_idx = self.code.add_constant(Value::str(name.resolve()));
            let static_arg_types = self.static_arg_types(*name, args);
            self.code.emit(OpCode::CallFunc {
                name_idx,
                arity: args.len() as u32,
                arg_sources_idx,
                literal_native_args: self.literal_native_args_mask(name, args),
                static_arg_types,
            });
            return;
        }
        if *name == crate::sym!("dd") && self.try_compile_dd_call(name, args) {
            return;
        }
        // The `start` statement prefix (the parser hands its block over as
        // the one closure argument): a dedicated op, ahead of the lexical
        // `&name` and routine lookups below, so neither a `my &start` nor a
        // user `sub start` takes it over -- no declaration shadows a
        // statement prefix in rakudo (#20441). The closure escapes to another
        // thread, so its captured-and-mutated locals become shared cells. The
        // prefix's block is always a plain `AnonSub` (`make_anon_sub`); a
        // pointy block or `sub` passed as `start(...)` is a routine call.
        if *name == crate::sym!("start")
            && let [arg] = args
            && crate::ast::start_block_body(arg).is_some_and(|(_, block)| !block)
            && let Some(Expr::Call { args, .. }) = self.lift_thunk_state(&Expr::Call {
                name: *name,
                args: args.to_vec(),
                listop: true,
            })
        {
            return self.compile_expr_call_inner(name, &args, suppress_listop_rewrite);
        }
        if *name == crate::sym!("start")
            && args.len() == 1
            && matches!(&args[0], Expr::AnonSub { .. })
        {
            self.compile_call_arg_with_escape(&args[0], true);
            self.code.emit(OpCode::StartPrefix);
            return;
        }
        // A `start` reading the `@_` / `%_` around it is that block too.
        if *name == crate::sym!("start")
            && let [arg @ Expr::AnonSubParams { params, .. }] = args
            && let Some((body, block)) = crate::ast::start_block_body(arg)
        {
            if !block {
                self.note_implicit_slurpy_reads(body);
            }
            // Without a block, the placeholders belong to the code around.
            if !block || params.iter().all(|p| self.placeholder_is_outer_slurpy(p)) {
                let body = if block {
                    body.to_vec()
                } else {
                    crate::ast::outer_placeholders::read_outer_placeholders(body)
                };
                let block = Expr::AnonSub {
                    body,
                    is_rw: false,
                    is_raw: false,
                    is_block: true,
                    doc: Default::default(),
                };
                self.compile_call_arg_with_escape(&block, true);
                self.code.emit(OpCode::StartPrefix);
                return;
            }
        }
        // A `my &f` binding visible right here SHADOWS any package/registry
        // routine of the same name, so the bare-name call must reach the
        // binding — exactly as `&f(...)` does. Without this, `my &f = ...; f(1)`
        // dispatched to an outer `sub f` and usually died on its arity ("Too few
        // positionals passed"). Compile it as the `&f(...)` form, which already
        // has an opcode (`CallOnCodeVar`).
        match name.with_str(|n| self.amp_binding_state(n)) {
            AmpBinding::Visible => {
                self.note_amp_shadowed_call(*name);
                let target = Expr::CodeVar(name.resolve());
                self.compile_expr_call_on(&target, args);
                return;
            }
            AmpBinding::ShadowedByRoutine => self.note_routine_shadowed_call(*name),
            AmpBinding::None => {}
        }
        // A routine an enclosing block declared is that block's `&name`
        // binding for this closure body (ADR-12529 phase 2): call it as
        // `&name(...)`, whose `&name` the closure captures from the
        // activation that created it (`block_lexsubs.rs`).
        if self.reads_enclosing_lexsub(*name) {
            let target = Expr::CodeVar(name.resolve());
            self.compile_expr_call_on_named(&target, args, true);
            let facts = self.static_arg_types(*name, args);
            if let Some(OpCode::CallOnCodeVar {
                static_arg_types, ..
            }) = self.code.ops.last_mut()
            {
                *static_arg_types = facts;
            }
            return;
        }
        if !name.with_str(|name| {
            own_list_routines::has_compiled_form(name)
                || own_list_routines::is_method_on_container(name, args)
        }) && let Some(core) = self.core_routine_hidden_elsewhere(*name)
        {
            self.compile_expr_call_on(&core, args);
            return;
        }
        // `f(...) = v` where `f` is a `my &f` binding. The parser lowers the
        // assignment to `__mutsu_assign_named_sub_lvalue("f", [args], value)`,
        // which hides the callee behind a string constant: the runtime then
        // resolves it against declared routines only, and — worse — the closure
        // free-var analysis never sees a read of `&f`, so a closure that ONLY
        // assigns through it does not capture it at all. Retarget the call at
        // the code variable itself, the same way the bare-call branch just
        // above does for a plain `f(...)`.
        // (A routine of an enclosing block is held as for a plain call.)
        if let Some(crate::lvalue_call::LvalueCall::AssignNamedSub(call)) =
            crate::lvalue_call::classify(name.as_str(), args)
            && let Expr::Literal(callee) = call.routine
            && let Some(callee) = callee.as_str()
        {
            self.note_lexsub_code_var(callee);
        }
        if let Some(crate::lvalue_call::LvalueCall::AssignNamedSub(call)) =
            crate::lvalue_call::classify(name.as_str(), args)
            && args.len() == 3
            && let Expr::Literal(callee) = call.routine
            && let Some(callee) = callee.as_str()
            && self.amp_binding_in_active_scope(callee)
        {
            self.note_amp_shadowed_call(crate::symbol::Symbol::intern(callee));
            let rewritten = [
                Expr::CodeVar(callee.to_string()),
                call.call_args.clone(),
                call.last.clone(),
            ];
            self.compile_expr_call_inner(
                &crate::symbol::Symbol::intern(crate::lvalue_call::ASSIGN_CALLABLE),
                &rewritten,
                suppress_listop_rewrite,
            );
            return;
        }
        // ADR-0110 §3.3: a call whose callee is a statically resolved TRIR
        // routine and whose arguments are all plain caller lexicals is ONE
        // opcode. Placed after the `my &f` shadow checks above, which are the
        // only way a bare name can mean something other than the routine this
        // compile just registered, and before every rewrite below, none of
        // which applies to a user routine call.
        if self.try_compile_trir_direct_call(name, args) {
            return;
        }
        let suppress_listop_rewrite =
            suppress_listop_rewrite || self.user_listop_shadows.contains(name.as_str());
        // `callframe`/`caller` inside N enclosing `for` blocks must report the
        // frames those blocks introduce. The block nesting is a compile-time
        // property of the call site, so capture it as a hidden `__callframe_blocks`
        // named arg for the runtime to offset the requested level (see
        // `Compiler::callframe_block_depth`). Guarded against re-injection so the
        // recursive re-dispatch terminates.
        if self.callframe_block_depth > 0
            && *name == crate::sym!("callframe")
            && !args
                .iter()
                .any(|a| Self::is_named_arg_key(a, "__callframe_blocks"))
        {
            let mut new_args = args.to_vec();
            new_args.push(Expr::Binary {
                left: Box::new(Expr::Literal(crate::ast::Literal::str(
                    "__callframe_blocks".to_string(),
                ))),
                op: crate::token_kind::TokenKind::FatArrow,
                right: Box::new(Expr::Literal(crate::ast::Literal::int(
                    self.callframe_block_depth as i64,
                ))),
                form: Default::default(),
            });
            self.compile_expr_call_inner(name, &new_args, suppress_listop_rewrite);
            return;
        }
        if let Some((decl, call)) = self.atomic_on_held_target(*name, args) {
            if let Some(decl) = &decl {
                self.compile_stmt(decl);
            }
            self.compile_expr(&call);
            return;
        }
        // Parser-rewritten atomic-op forms (`⚛$x`, `$x ⚛= v`, `$x⚛++`) arrive
        // here already lowered to `__mutsu_atomic_*_var(<var-name-literal>, …)`
        // (the explicit `atomic-fetch($x)` / `cas($x, …)` named forms are handled
        // by their dedicated branches below). The builtin resolves its target by
        // NAME from env, so record the target local for the gated
        // `needs_env_sync` fold. Recording only; compilation proceeds normally.
        let atomic_helper_target = name.with_str(|n| {
            if ((n.starts_with("__mutsu_atomic_") && n.ends_with("_var"))
                || n == "__mutsu_cas_var"
                || n == "__mutsu_cas_add_var")
                && let Some(Expr::Literal(lit)) = args.first()
                && let crate::ast::LitView::Str(vn) = lit.view()
            {
                return Some(vn.to_string());
            }
            None
        });
        if let Some(vn) = &atomic_helper_target {
            self.note_atomic_env_sync_target(vn, true);
        }
        // `⚛$x` and `$x ⚛= v` are the lenient atomics: any scalar, but not a
        // narrow native integer (#12008). Their `atomic-fetch($x)` /
        // `atomic-assign($x, v)` spellings are guarded by their own branches below.
        if (*name == crate::sym!("__mutsu_atomic_fetch_var")
            || *name == crate::sym!("__mutsu_atomic_store_var"))
            && let Some(vn) = &atomic_helper_target
        {
            self.emit_lenient_atomic_guard(vn, false);
        }
        // The target literal names a variable; tag it with the slot of the
        // binding this call site reaches, so a same-named shadow cannot answer
        // for it (#12006). The remaining operands are plain values.
        if let Some(vn) = &atomic_helper_target
            && self.atomic_target_slot(vn).is_some()
        {
            self.emit_atomic_target(vn);
            for arg in &args[1..] {
                self.compile_expr(arg);
            }
            let name_idx = self.code.add_constant(Value::str(name.resolve()));
            self.code.emit(OpCode::CallFunc {
                name_idx,
                arity: args.len() as u32,
                arg_sources_idx: None,
                literal_native_args: 0,
                static_arg_types: crate::opcode::StaticArgTypes::NONE,
            });
            return;
        }
        // `(do { $x }) = v`, `(if $c { $x } else { $y }) = v`: the container the
        // last statement answers is assigned. `(@a[0] := @x) = v`: the bound one.
        if let Some(crate::lvalue_call::LvalueCall::AssignCallable(call)) =
            crate::lvalue_call::classify(name.as_str(), args)
            && args.len() == 3
            && Self::answers_assignable(call.callable)
        {
            let result = self.assign_to_call_result(call.callable.clone(), call.value.clone());
            self.compile_expr(&result);
            return;
        }
        // `(($x = 5) = 6) = 7`: the inner assignments run first.
        if let Some(crate::lvalue_call::LvalueCall::AssignCallable(call)) =
            crate::lvalue_call::classify(name.as_str(), args)
            && args.len() == 3
            && let Some(source) = self.run_assign_to_assigned(call.callable)
        {
            self.compile_expr(&crate::rakuast::lower_expression_assign(
                crate::ast::parsed::Assign::written(source, call.value.clone()),
            ));
            return;
        }
        // `($p, $q)».v = 5, 6`: the attributes are assigned one by one.
        if let Some(crate::lvalue_call::LvalueCall::AssignCallable(call)) =
            crate::lvalue_call::classify(name.as_str(), args)
            && matches!(call.callable.peel_parens(), Expr::HyperMethodCall { .. })
            && let Some(cells) =
                self.core_list_cells(call.callable, super::list_item_cells::containers_source)
        {
            let mut args = args.to_vec();
            args[0] = cells;
            return self.compile_expr(&Expr::Call {
                name: *name,
                args,
                listop: Default::default(),
            });
        }
        // (state $x) = expr  /  (state @x) = expr  /  (state %x) = expr
        // The parser emits __mutsu_assign_callable_lvalue(DoStmt(VarDecl{..}), [], rhs).
        // We compile this as: declare the state var, then unconditionally assign the RHS.
        if let Some(crate::lvalue_call::LvalueCall::AssignCallable(call)) =
            crate::lvalue_call::classify(name.as_str(), args)
            && args.len() == 3
            && let Expr::DoStmt(stmt) = call.callable
            // `(my $x += 1) = 2` declares and assigns, then assigns again.
            && let Stmt::VarDecl {
                name: var_name,
                is_state,
                ..
            } = crate::ast::decl_compound_assign::declared(stmt).unwrap_or(stmt)
        {
            let is_state = *is_state;
            // 1. Compile the VarDecl (handles state init)
            self.compile_stmt(stmt);
            // VarDecl doesn't push to stack, so no pop needed.
            // 2. Compile the RHS value
            self.compile_expr(call.value);
            // 3. Assign to the variable. AssignExpr/AssignExprLocal pop the
            //    value and PUSH the assignment result themselves (assignment
            //    is an expression), so no Dup — an extra copy here leaks a
            //    stack slot and corrupts an enclosing expression's operands
            //    (`65 +< ((state $m = 24) -= 8)` shifted 16 by 16).
            // 4. Prefer the baked slot so a `(my $a)`
            //    that shadows an enclosing `$a` writes its own slot — §1.4).
            //    EXCEPTION: any AGGREGATE (`@`/`%`) paren-decl target must stay
            //    on the by-name `AssignExpr` even under shadow slots (§1.3
            //    S15/S17). `AssignExprLocal` deliberately REPLACES the slot for
            //    `@`/`%` targets (whole-reassignment semantics), while the
            //    by-name assign writes IN PLACE through container identity.
            //    Two ways the replace breaks:
            //    - `(state @x) = …`: a state aggregate lives in a shared
            //      `ContainerRef` cell (StateVarInit) that the persisted state
            //      store, the slot, and the env all alias; replacing the slot
            //      detaches it from the persisted cell, so the next call
            //      restores the stale cell and the per-call reassignment is
            //      lost (S04-declarations/state.t #13).
            //    - `(my @y) = [42, @y]` (the `.raku.EVAL` circular-roundtrip
            //      shape): the RHS captures the container the declaration just
            //      created; the in-place assign makes element 1 that SAME
            //      container (a cycle), while the slot replace leaves the
            //      captured container empty and the cycle broken
            //      (S32-array/perl.t #7).
            //    By-name is what the default build emits anyway, so this is
            //    byte-identical OFF; aggregate shadowing stays coherent through
            //    container/env identity (aggregate reads are env-first), not
            //    slot position.
            let var_name = var_name.clone();
            if is_state || var_name.starts_with('@') || var_name.starts_with('%') {
                let name_idx = self.variable_name_constant(&var_name);
                self.code.emit(OpCode::AssignExpr(name_idx, false));
            } else {
                self.emit_assign_local_or_name(&var_name);
            }
            return;
        } else if let Some(crate::lvalue_call::LvalueCall::AssignCallable(call)) =
            crate::lvalue_call::classify(name.as_str(), args)
            && args.len() == 3
            && let Expr::AssignExpr { name: var_name, .. } = call.callable
        {
            // `($c := $d) = 4` assigns through the binding just made.
            // `($c = 3) = 4`: an assignment yields the assigned container as an
            // lvalue, so the outer assignment writes through to the same
            // variable. Run the inner assignment for its side effect, then
            // assign the RHS to the same variable. (No Dup: the assign op
            // pushes its own result — see the VarDecl arm above.)
            self.compile_expr(call.callable);
            self.code.emit(OpCode::Pop);
            self.compile_expr(call.value);
            let var_name = var_name.clone();
            self.emit_assign_local_or_name(&var_name);
            return;
        } else if let Some(crate::lvalue_call::LvalueCall::AssignCallable(call)) =
            crate::lvalue_call::classify(name.as_str(), args)
            && args.len() == 3
            && let Expr::IndexAssign {
                target,
                index,
                is_positional,
                ..
            } = call.callable
        {
            // `(@a[i] = v) = w` / `(@a[i,j] = @x) = @y` (the S02-types/array.t
            // "hat trick"): an index/slice assignment yields the assigned
            // element(s) as an lvalue, so the outer assignment writes through to
            // the SAME subscript. Run the inner assignment for its side effect,
            // then assign the RHS to `@a[i]` again — mirroring the scalar
            // `($c = 3) = 4` case above. The re-assignment's own result stays on
            // the stack (assignment is an expression).
            self.compile_expr(call.callable);
            self.code.emit(OpCode::Pop);
            let outer = Expr::IndexAssign {
                target: target.clone(),
                index: index.clone(),
                value: Box::new(call.value.clone()),
                is_positional: *is_positional,
                spelling: Default::default(),
            };
            self.compile_expr(&outer);
            return;
        } else if let Some(crate::lvalue_call::LvalueCall::AssignCallable(call)) =
            crate::lvalue_call::classify(name.as_str(), args)
            && args.len() == 3
            && let Some(Expr::Ternary {
                cond,
                then_expr,
                else_expr,
            }) = super::container_choice::xor_as_conditional(call.callable)
        {
            // `($x ^^ $y) = rhs`: the one true operand is assigned.
            self.compile_expr(&Expr::Ternary {
                cond,
                then_expr: Box::new(Self::ternary_branch_assign(&then_expr, call.value)),
                else_expr: Box::new(Self::ternary_branch_assign(&else_expr, call.value)),
            });
            return;
        } else if let Some(crate::lvalue_call::LvalueCall::AssignCallable(call)) =
            crate::lvalue_call::classify(name.as_str(), args)
            && args.len() == 3
            && let Expr::Ternary {
                cond,
                then_expr,
                else_expr,
            } = call.callable
        {
            // `(cond ?? $a !! $b) = rhs`: the ternary yields whichever branch is
            // the selected lvalue, then the assignment writes through to it.
            // Desugar to `cond ?? ($a = rhs) !! ($b = rhs)` so only the taken
            // branch is assigned (and rhs is evaluated once, in that branch). A
            // non-lvalue branch (`cond ?? 9 !! $x = rhs`) desugars to an RO-error
            // form via `ternary_branch_assign`, raising only if that branch is
            // selected -- raku accepts the assignment when the lvalue branch wins.
            let then_assign = Self::ternary_branch_assign(then_expr, call.value);
            let else_assign = Self::ternary_branch_assign(else_expr, call.value);
            let desugared = Expr::Ternary {
                cond: cond.clone(),
                then_expr: Box::new(then_assign),
                else_expr: Box::new(else_assign),
            };
            self.compile_expr(&desugared);
            return;
        } else if let Some(crate::lvalue_call::LvalueCall::AssignCallable(call)) =
            crate::lvalue_call::classify(name.as_str(), args)
            && args.len() == 3
            && let Expr::Binary {
                left, op, right, ..
            } = call.callable
            && matches!(
                op,
                crate::token_kind::TokenKind::SlashSlash
                    | crate::token_kind::TokenKind::OrOr
                    | crate::token_kind::TokenKind::OrWord
                    | crate::token_kind::TokenKind::AndAnd
                    | crate::token_kind::TokenKind::AndWord
            )
        {
            // `A // B = v` (`//` binds tighter than `=`), `(A || B) = v`,
            // `(A && B) = v`: the operator yields the selected operand's
            // container, so the assignment writes to whichever side it
            // picked. `A` is evaluated once for the decision; a non-lvalue `A`
            // that gets picked is refused like `(cond ?? 9 !! $x) = v`.
            let tmp = format!("__mutsu_logical_lvalue_{}", self.code.constants.len());
            let tmp_var = Expr::Var(tmp.clone());
            let left_assign = Self::assign_expr_for_lvalue(left, call.value).unwrap_or_else(|| {
                Expr::desugar_block(vec![
                    Stmt::Expr(call.value.clone()),
                    Stmt::Expr(Expr::Call {
                        name: crate::symbol::Symbol::intern("__mutsu_assignment_ro"),
                        args: Vec::new(),
                        listop: false,
                    }),
                ])
            });
            let right_assign = Self::ternary_branch_assign(right, call.value);
            let (cond, then_assign, else_assign) = match op {
                crate::token_kind::TokenKind::SlashSlash => (
                    Expr::Call {
                        name: crate::symbol::Symbol::intern("defined"),
                        args: vec![tmp_var],
                        listop: false,
                    },
                    left_assign,
                    right_assign,
                ),
                crate::token_kind::TokenKind::OrOr | crate::token_kind::TokenKind::OrWord => {
                    (tmp_var, left_assign, right_assign)
                }
                _ => (tmp_var, right_assign, left_assign),
            };
            let desugared = Expr::desugar_block(vec![
                Stmt::VarDecl {
                    marks: Default::default(),
                    anonymous: false,
                    name: tmp,
                    expr: (**left).clone(),
                    type_constraint: None,
                    is_state: false,
                    is_our: false,
                    is_dynamic: false,
                    is_export: false,
                    export_tags: Vec::new(),
                    custom_traits: Vec::new(),
                    has_initializer: false,
                    constant: None,
                    bind: None,
                    where_constraint: None,
                },
                Stmt::Expr(Expr::Ternary {
                    cond: Box::new(cond),
                    then_expr: Box::new(then_assign),
                    else_expr: Box::new(else_assign),
                }),
            ]);
            self.compile_expr(&desugared);
            return;
        } else if let Some(crate::lvalue_call::LvalueCall::AssignCallable(call)) =
            crate::lvalue_call::classify(name.as_str(), args)
            && !call.is_call
            && let array @ Expr::BracketArray(..) = call.callable.peel_parens()
        {
            // `[$a, $b] = LIST` assigns to the array it composes.
            self.compile_expr(array);
            let (_, array) = self.store_list_assign_temp("@", "array");
            self.compile_expr(&crate::parser::assign_to_target_expr(
                Expr::ArrayVar(array),
                call.value.clone(),
            ));
            return;
        } else if let Some(crate::lvalue_call::LvalueCall::AssignCallable(call)) =
            crate::lvalue_call::classify(name.as_str(), args)
            && args.len() == 3
            && let Expr::ArrayLiteral(targets) = call.callable
            && let Some((saves, targets)) = split_saves(targets)
        {
            // `(temp $x, $y) = LIST` saves `$x`, then assigns the variables.
            let sunk_result = std::mem::take(&mut self.sunk_list_assign_result);
            for save in &saves {
                self.compile_stmt(save);
            }
            self.sunk_list_assign_result = sunk_result;
            self.compile_expr(&Expr::Call {
                name: *name,
                listop: false,
                args: vec![
                    Expr::ArrayLiteral(targets),
                    args[1].clone(),
                    args[2].clone(),
                ],
            });
            return;
        } else if let Some(crate::lvalue_call::LvalueCall::AssignCallable(call)) =
            crate::lvalue_call::classify(name.as_str(), args)
            && args.len() == 3
            && let Expr::ArrayLiteral(targets) = call.callable
            && targets.iter().all(is_list_assign_target)
        {
            // ($a, $b, ...) = expr -- list assignment to existing variables
            // Consume the sunk-result flag immediately, before compiling the
            // RHS or anything else below: a chained/nested list assignment
            // used as THIS one's RHS (`($a,$b) = (($c,$d) = ...)`) must not
            // inherit it — its own result value is genuinely consumed here.
            let sunk_result = std::mem::take(&mut self.sunk_list_assign_result);
            // The value of the assignment keeps the lists of variables.
            let written: Vec<Expr> = targets.clone();
            let sized = self.size_list_assign_targets(&flatten_variable_lists(targets));
            let targets = &sized.targets;
            let prefix_count = sized.value_count();
            // Nothing reads the list past the values of the targets.
            let values_only = sized.takes_values_only() && prefix_count > 0;
            if values_only
                && sunk_result
                && let Some(names) = super::list_assign_values::plain_scalars(targets)
            {
                self.assign_list_to_scalars(&names, call.value);
                let nil_idx = self.code.add_constant(Value::NIL);
                self.code.emit(OpCode::LoadConst(nil_idx));
                return;
            }
            // 1. Compile the RHS and flatten to a list
            let values = if values_only {
                Some(self.store_list_assign_values(call.value, prefix_count))
            } else {
                self.compile_list_assign_source(call.value);
                None
            };
            // Store RHS in a temp variable for indexing
            let tmp_name = format!(
                "__mutsu_destructure_assign_tmp_{}",
                self.code.constants.len()
            );
            let tmp_idx = self.code.add_constant(Value::str(tmp_name.clone()));
            if values.is_none() {
                self.code.emit(OpCode::Dup);
                self.emit_store_by_name(tmp_idx);
                // SetGlobal preserves the value for expression context. The
                // assignment loop reads the snapshot through tmp_name, so the
                // duplicate must not remain below the later call arguments. It is
                // not a sunk value: a lazy one runs as the targets read it.
                self.code.emit(OpCode::SinkPopAssign);
            }
            // List assignment copies RHS *values* into the LHS containers, and
            // the whole RHS is decontainerized into a value buffer BEFORE any LHS
            // is written (`($p, $q) = ($q, $p)` swaps, `($a, $b) = ($x, ++$x)`
            // yields `4, 4`). With list-element container aliasing the RHS list
            // holds live `ContainerRef` cells that may alias the LHS targets, so
            // reading them lazily during the write loop would let an earlier
            // write corrupt a later read. Snapshot the decontainerized *prefix*
            // (the elements consumed by the non-slurpy scalar/index/whatever
            // targets, count known at compile time) into a separate `snap`
            // global up front; the write loop then reads scalar/index values
            // from `snap` while the greedy `@`/`%` slurpy still reads the raw
            // lazy tail from `tmp` (so `($a, $b) = 1..Inf` stays lazy).
            let snap_name = format!("__mutsu_destructure_snap_{}", self.code.constants.len());
            let snap_idx = self.code.add_constant(Value::str(snap_name.clone()));
            // With a target only the run time can size, the values are taken
            // from one list that shrinks target by target.
            let run_time_widths = sized.has_run_time_width();
            let (tmp_name, snap_name, snap_idx) = if run_time_widths {
                self.emit_read_by_name(tmp_idx);
                self.code
                    .emit(OpCode::ListAssignStep(ListAssignStep::Snapshot));
                self.emit_store_by_name(tmp_idx);
                (tmp_name.clone(), tmp_name, tmp_idx)
            } else if let Some(values) = values.clone() {
                (tmp_name, values, snap_idx)
            } else {
                (tmp_name, snap_name, snap_idx)
            };
            if values.is_none() && prefix_count > 0 && !run_time_widths {
                let slice = Expr::Index {
                    target: Box::new(Expr::Var(tmp_name.clone())),
                    index: Box::new(Expr::ArrayLiteral(
                        (0..prefix_count)
                            .map(|k| Expr::Literal(crate::ast::Literal::int(k as i64)))
                            .collect(),
                    )),
                    is_positional: true,
                    spelling: Default::default(),
                };
                self.compile_expr(&slice);
                self.code.emit(OpCode::DecontListElems);
                self.emit_store_by_name(snap_idx);
            }
            // For each target variable, index into the RHS and assign.
            // `offset` is the running count of RHS items already consumed. Each
            // scalar target consumes one item; a positional *slice* target
            // (`@a[1,2]`) consumes as many items as its width, assigned as a
            // slice. The FIRST `@`/`%` target is greedy: it slurps all remaining
            // RHS values via `.skip(offset)`; what the targets after it receive
            // is in `sized.takes` (`(*, @b, $c) = 1..4` → `@b` is `[2,3,4]`,
            // `$c` is undefined). When one of them receives values, the greedy
            // target is written last.
            let rest_is_late = sized.rest_is_late();
            let mut late_rest: Option<Expr> = None;
            let mut offset: usize = 0;
            for (at, target) in targets.iter().enumerate() {
                // An inline `my $x` / `my @a` declaration in the LHS list
                // (`(my $x, my $y) = 1, 2`) declares the variable first, then
                // behaves exactly like a plain Var/ArrayVar/HashVar target. The
                // VarDecl carries the sigil for aggregates (`@a`/`%h`) but not
                // for scalars (`x`).
                let declared_target;
                let target: &Expr = if let Expr::DoStmt(stmt) = target
                    && let Some(variable) = declared_variable(target)
                {
                    self.compile_stmt(stmt);
                    declared_target = variable;
                    &declared_target
                } else {
                    target
                };
                let takes = sized.takes[at];
                let nothing = takes == Takes::Nothing;
                let start = self.code.ops.len();
                match target {
                    _ if let Takes::ValueIfAny(width) = takes => {
                        let values = self.take_list_assign_values(
                            tmp_idx,
                            width,
                            std::mem::take(&mut offset),
                            true,
                        );
                        if !matches!(target, Expr::Whatever) {
                            let value = Expr::Index {
                                target: Box::new(Expr::Var(values)),
                                index: Box::new(Expr::Literal(crate::ast::Literal::int(0))),
                                is_positional: true,
                                spelling: Default::default(),
                            };
                            self.compile_expr(&crate::parser::assign_to_target_expr(
                                target.clone(),
                                value,
                            ));
                            self.code.emit(OpCode::Pop);
                        }
                    }
                    Expr::Index { .. } | Expr::MultiDimIndex { .. }
                        if let Some(width) = sized.widths[at] =>
                    {
                        let value = Expr::Var(self.take_list_assign_values(
                            tmp_idx,
                            width,
                            std::mem::take(&mut offset),
                            false,
                        ));
                        self.compile_expr(&crate::parser::assign_to_target_expr(
                            target.clone(),
                            value,
                        ));
                        self.code.emit(OpCode::Pop);
                    }
                    Expr::Var(var_name) | Expr::CodeVar(var_name) => {
                        if nothing {
                            let nil_idx = self.code.add_constant(Value::NIL);
                            self.code.emit(OpCode::LoadConst(nil_idx));
                        } else {
                            // Read the decontainerized value from the prefix
                            // snapshot (see the snapshot note above), not the raw
                            // aliased `tmp`.
                            self.compile_expr(&Expr::Var(snap_name.clone()));
                            let idx = self.code.add_constant(Value::int(offset as i64));
                            self.code.emit(OpCode::LoadConst(idx));
                            self.code.emit(OpCode::Index {
                                is_positional: true,
                            });
                        }
                        if matches!(target, Expr::CodeVar(_)) {
                            let name = format!("&{var_name}");
                            // The value is an element of the list, so nothing
                            // is known of it here.
                            let item = Expr::Var(snap_name.clone());
                            self.emit_code_var_check(
                                &name,
                                &item,
                                crate::opcode::CodeVarStore::Assign,
                            );
                            if self.code_name_is_routine(&name) {
                                self.code.emit(OpCode::AssignReadOnly);
                            }
                            self.emit_assign_local_or_name(&name);
                        } else {
                            self.emit_assign_local_or_name(var_name);
                        }
                        self.code.emit(OpCode::Pop);
                        offset += usize::from(!nothing);
                    }
                    Expr::ArrayVar(_) | Expr::HashVar(_) if sized.one_value[at] => {
                        let value = Expr::Index {
                            target: Box::new(Expr::Var(snap_name.clone())),
                            index: Box::new(Expr::Literal(crate::ast::Literal::int(offset as i64))),
                            is_positional: true,
                            spelling: Default::default(),
                        };
                        self.compile_expr(&crate::parser::assign_to_target_expr(
                            target.clone(),
                            value,
                        ));
                        self.code.emit(OpCode::Pop);
                        offset += usize::from(!nothing);
                    }
                    _ if nothing && is_aggregate(target) => {
                        self.assign_list_rest(target, None);
                    }
                    _ if rest_is_late && (is_aggregate(target) || takes == Takes::Rest) => {
                        late_rest = Some(target.clone());
                    }
                    _ if is_aggregate(target) || takes == Takes::Rest => {
                        self.assign_list_rest(target, Some((&tmp_name, offset)));
                    }
                    Expr::Index {
                        target,
                        index,
                        is_positional,
                        ..
                    } => {
                        // A slice (`@a[1,2]`, `%h<a b>`) is a multi-item target:
                        // it consumes `width` RHS items and receives them as a
                        // slice. A single-index target consumes one item.
                        let width = target_width(index);
                        // Read from the decontainerized prefix snapshot.
                        let rhs_item = if nothing {
                            Expr::Literal(crate::ast::Literal::NIL)
                        } else if width > 1 {
                            Expr::Index {
                                target: Box::new(Expr::Var(snap_name.clone())),
                                index: Box::new(Expr::ArrayLiteral(
                                    (offset..offset + width)
                                        .map(|k| Expr::Literal(crate::ast::Literal::int(k as i64)))
                                        .collect(),
                                )),
                                is_positional: true,
                                spelling: Default::default(),
                            }
                        } else {
                            Expr::Index {
                                target: Box::new(Expr::Var(snap_name.clone())),
                                index: Box::new(Expr::Literal(crate::ast::Literal::int(
                                    offset as i64,
                                ))),
                                is_positional: true,
                                spelling: Default::default(),
                            }
                        };
                        self.compile_expr(&Expr::IndexAssign {
                            target: target.clone(),
                            index: index.clone(),
                            value: Box::new(rhs_item),
                            is_positional: *is_positional,
                            spelling: Default::default(),
                        });
                        self.code.emit(OpCode::Pop);
                        offset += if nothing { 0 } else { width };
                    }
                    // `($current, @lanes[$x;$y]) = @lanes[$x;$y], $rotated`
                    // (Digest::SHA3's `KeccakF1600`): a multi-dimensional
                    // subscript is a single-item target, like a single-index
                    // `@a[i]` one. Without this arm the whole list assignment
                    // failed the target gate above and fell through to the
                    // runtime's "cannot assign through non-callable value".
                    Expr::MultiDimIndex {
                        target,
                        dimensions,
                        is_positional,
                    } => {
                        let rhs_item = if nothing {
                            Expr::Literal(crate::ast::Literal::NIL)
                        } else {
                            Expr::Index {
                                target: Box::new(Expr::Var(snap_name.clone())),
                                index: Box::new(Expr::Literal(crate::ast::Literal::int(
                                    offset as i64,
                                ))),
                                is_positional: true,
                                spelling: Default::default(),
                            }
                        };
                        self.compile_expr(&Expr::MultiDimIndexAssign {
                            target: target.clone(),
                            dimensions: dimensions.clone(),
                            value: Box::new(rhs_item),
                            is_positional: *is_positional,
                        });
                        self.code.emit(OpCode::Pop);
                        offset += usize::from(!nothing);
                    }
                    // `($o.x, $y) = 5, 6`: a method-call target (an `is rw`
                    // accessor, `$o.AT-POS(i)`, an indirect `$o."$n"()`) is a
                    // single-item target written through the same lowering as
                    // the item assignment `$o.x = v`, so the accessor's returned
                    // container receives the value.
                    Expr::MethodCall { .. } | Expr::DynamicMethodCall { .. } => {
                        let rhs_item = if nothing {
                            Expr::Literal(crate::ast::Literal::NIL)
                        } else {
                            Expr::Index {
                                target: Box::new(Expr::Var(snap_name.clone())),
                                index: Box::new(Expr::Literal(crate::ast::Literal::int(
                                    offset as i64,
                                ))),
                                is_positional: true,
                                spelling: Default::default(),
                            }
                        };
                        self.compile_expr(&crate::parser::assign_to_target_expr(
                            target.clone(),
                            rhs_item,
                        ));
                        self.code.emit(OpCode::Pop);
                        offset += usize::from(!nothing);
                    }
                    _ => {
                        // Whatever (`*`) discard slot consumes one item.
                        offset += usize::from(!nothing);
                    }
                }
                // An element without a container refuses the list assignment as
                // a modification, not as `infix:<=>` does.
                if matches!(target, Expr::Index { .. }) {
                    self.code.mark_compound_store(start);
                }
            }
            if let Some(target) = late_rest {
                self.assign_list_rest(&target, Some((&tmp_name, offset)));
            }
            // The rvalue of a list assignment is the LHS list (the targets that
            // were assigned), read back after the assignment -- NOT the whole RHS.
            // `(($a, $b) = 1, 2, 3)` in list context is `($a, $b)` = `(1, 2)`, so
            // its `.elems` is the number of targets, a `*` among them; `@`/`%`
            // slurpy targets contribute their (flattened) contents.
            //
            // When the caller already told us this value is about to be
            // unconditionally discarded (a bare `($a,$b) = ...;` statement,
            // `sunk_result`), skip building it: the real construction tags each
            // target with `WrapVarRef` and boxes it into a shared `ContainerRef`
            // cell written into the flat `env` (list-element container
            // aliasing, so a later mutation of `$a` is visible through the
            // returned list) — worthless work when nothing reads the result,
            // and actively harmful, since that stale cell then corrupts the
            // NEXT by-name reader of the same env key (see
            // `todo/deep/sunk-list-reassign-leaks-containerref-into-shared-env.md`).
            if sunk_result {
                let nil_idx = self.code.add_constant(Value::NIL);
                self.code.emit(OpCode::LoadConst(nil_idx));
                return;
            }
            // An inline `my $x` target was already declared+assigned in the loop
            // above; read it back as its plain Var/ArrayVar/HashVar so this does
            // NOT re-run the declaration (which would re-initialize it to Nil).
            let mut assigned = targets
                .iter()
                .map(|t| declared_variable(t).unwrap_or_else(|| t.clone()));
            let result_targets: Vec<Expr> = written
                .iter()
                .map(|t| match t.peel_parens() {
                    Expr::ArrayLiteral(items) if is_variable_list(t) => {
                        Expr::ArrayLiteral(assigned.by_ref().take(items.len()).collect())
                    }
                    _ => assigned.next().unwrap_or(Expr::Whatever),
                })
                .collect();
            self.compile_expr(&Expr::ArrayLiteral(result_targets));
            return;
        } else if let Some(crate::lvalue_call::LvalueCall::AssignCallable(call)) =
            crate::lvalue_call::classify(name.as_str(), args)
            && matches!(&args[1], Expr::ArrayLiteral(call_args) if call.is_call || !call_args.is_empty())
        {
            // `callable(args) = value`: the VM makes the call and writes
            // through what it returns (#21252), `$obj() = value` included
            // (#21349). The argument array and the evaluation order are the
            // runtime builtin's.
            self.compile_expr(call.callable);
            self.pending_code_arg_list = true;
            self.pending_named_arg_list = true;
            self.compile_expr(&args[1]);
            self.pending_code_arg_list = false;
            self.pending_named_arg_list = false;
            self.emit_run_assigned_call(LvalueCallForm::AssignCallable, *name, args, call.value);
            self.compile_expr(call.value);
            self.code.emit(OpCode::AssignCallOnValue);
            self.mark_assigned_call_site(*name, args);
            return;
        } else if let Some(crate::lvalue_call::LvalueCall::AssignMethod(call)) =
            crate::lvalue_call::classify(name.as_str(), args)
            && args.len() >= 4
            && matches!(call.invocant, Expr::Index { .. })
            && matches!(call.method, Expr::Literal(method) if method.as_str() == Some("substr-rw"))
        {
            // `@a[0].substr-rw(1, 1) = "X"` writes through the element's own
            // container, and dies where the element has none (a `List`'s).
            self.compile_expr(call.invocant);
            self.mark_trailing_index_as_invocant_ref(call.invocant, false, false, true);
            self.compile_expr(call.method);
            self.compile_assigned_method_args(call.method_args);
            self.emit_run_assigned_call(LvalueCallForm::AssignMethod, *name, args, call.value);
            self.compile_expr(call.value);
            let name_idx = self.code.add_constant(Value::str(name.resolve()));
            self.code.emit(OpCode::CallFunc {
                name_idx,
                arity: 4,
                arg_sources_idx: None,
                literal_native_args: 0,
                static_arg_types: crate::opcode::StaticArgTypes::NONE,
            });
            self.mark_assigned_call_site(*name, args);
            return;
        } else if let Some(crate::lvalue_call::LvalueCall::AssignMethod(call)) =
            crate::lvalue_call::classify(name.as_str(), args)
            && args.len() >= 4
            && let Expr::Index {
                target: index_target,
                index: index_key,
                is_positional: index_is_positional,
                ..
            } = call.invocant
            && let Some(var_name) = self.postfix_index_name(index_target)
        {
            let target_slot = self.local_map.get(&var_name).copied();
            let tmp_target_name = format!(
                "{}{}",
                crate::lvalue_call::ELEMENT_TARGET_TEMP,
                self.code.constants.len()
            );
            let tmp_target_idx = self.code.add_constant(Value::str(tmp_target_name));
            let call_name_idx = self.code.add_constant(Value::str(name.resolve()));
            let var_name_idx = self.code.add_constant(Value::str(var_name));

            self.compile_expr(call.invocant);
            // The temporary names the element's value. Bound to its container,
            // the next iteration of a loop would write through it.
            self.code.emit(OpCode::DerefContainer);
            self.code.emit(OpCode::Dup);
            self.emit_store_by_name(tmp_target_idx);

            self.emit_read_by_name(tmp_target_idx);
            self.compile_expr(call.method);
            self.compile_assigned_method_args(call.method_args);
            self.emit_run_assigned_call(LvalueCallForm::AssignMethod, *name, args, call.value);
            self.compile_expr(call.value);
            self.code.emit(OpCode::LoadConst(tmp_target_idx));
            self.code.emit(OpCode::CallFunc {
                name_idx: call_name_idx,
                arity: 5,
                arg_sources_idx: None,
                literal_native_args: 0,
                static_arg_types: crate::opcode::StaticArgTypes::NONE,
            });
            self.mark_assigned_call_site(*name, args);
            let kept = self.emit_unless_element_replaced(tmp_target_idx);

            self.emit_read_by_name(tmp_target_idx);
            self.compile_expr(index_key);
            // The element write-back must keep the subscript's own axis: an
            // associative target (`$r<baz>.text = v` on a class with both
            // ASSIGN-KEY and ASSIGN-POS) dispatches ASSIGN-KEY, not
            // ASSIGN-POS("baz", ...) — Text::CSV's CSV::Row died on the int
            // type check of its ASSIGN-POS (91_csv_cb.t test 16).
            self.emit_index_assign_named(
                var_name_idx,
                target_slot,
                expr_index_assign_emit::IndexAssignFlags {
                    is_positional: *index_is_positional,
                    index_first: false,
                    concat_append: false,
                    element_share: false,
                },
                index_key,
            );
            self.code
                .mark_store(self.code.ops.len() - 1, CompoundStore::WriteBack);
            self.code.emit(OpCode::Pop);
            self.code.patch_jump(kept);
            return;
        } else if let Some(crate::lvalue_call::LvalueCall::AssignMethod(call)) =
            crate::lvalue_call::classify(name.as_str(), args)
            && args.len() >= 4
            && let Expr::Index {
                target: index_target,
                ..
            } = call.invocant
            && matches!(index_target.as_ref(), Expr::Index { .. })
            && index_target.index_root().container_var_key().is_some()
        {
            // A chained subscript target (`%h<a><b>.substr-rw(0, 1) = v`): the
            // method mutates a detached copy of the element, so evaluate the
            // element once into a temporary, run the method on it, and store
            // the temporary back through the same chained subscript.
            let tmp_target_name = format!(
                "{}{}",
                crate::lvalue_call::ELEMENT_TARGET_TEMP,
                self.code.constants.len()
            );
            let tmp_target_idx = self.code.add_constant(Value::str(tmp_target_name.clone()));
            let call_name_idx = self.code.add_constant(Value::str(name.resolve()));

            self.compile_expr(call.invocant);
            // The temporary names the element's value. Bound to its container,
            // the next iteration of a loop would write through it.
            self.code.emit(OpCode::DerefContainer);
            self.code.emit(OpCode::Dup);
            self.emit_store_by_name(tmp_target_idx);

            self.emit_read_by_name(tmp_target_idx);
            self.compile_expr(call.method);
            self.compile_assigned_method_args(call.method_args);
            self.emit_run_assigned_call(LvalueCallForm::AssignMethod, *name, args, call.value);
            self.compile_expr(call.value);
            self.code.emit(OpCode::LoadConst(tmp_target_idx));
            self.code.emit(OpCode::CallFunc {
                name_idx: call_name_idx,
                arity: 5,
                arg_sources_idx: None,
                literal_native_args: 0,
                static_arg_types: crate::opcode::StaticArgTypes::NONE,
            });
            let kept = self.emit_unless_element_replaced(tmp_target_idx);

            let start = self.code.ops.len();
            self.compile_expr(&crate::parser::assign_to_target_expr(
                args[0].clone(),
                Expr::Var(tmp_target_name),
            ));
            self.code.mark_store(start, CompoundStore::WriteBack);
            self.code.emit(OpCode::Pop);
            self.code.patch_jump(kept);
            return;
        } else if *name == crate::sym!("atomic-fetch")
            && args.len() == 1
            && let Expr::Var(var_name) = &args[0]
        {
            let call_name_idx = self
                .code
                .add_constant(Value::str_from("__mutsu_atomic_fetch_var"));
            self.emit_lenient_atomic_guard(var_name, false);
            self.note_atomic_env_sync_target(var_name, true);
            self.emit_atomic_target(var_name);
            self.code.emit(OpCode::CallFunc {
                name_idx: call_name_idx,
                arity: 1,
                arg_sources_idx: None,
                literal_native_args: 0,
                static_arg_types: crate::opcode::StaticArgTypes::NONE,
            });
            return;
        } else if *name == crate::sym!("atomic-assign")
            && args.len() == 2
            && let Expr::Var(var_name) = &args[0]
        {
            let call_name_idx = self
                .code
                .add_constant(Value::str_from("__mutsu_atomic_store_var"));
            self.emit_lenient_atomic_guard(var_name, false);
            self.note_atomic_env_sync_target(var_name, true);
            self.emit_atomic_target(var_name);
            self.compile_expr(&args[1]);
            self.code.emit(OpCode::CallFunc {
                name_idx: call_name_idx,
                arity: 2,
                arg_sources_idx: None,
                literal_native_args: 0,
                static_arg_types: crate::opcode::StaticArgTypes::NONE,
            });
            return;
        } else if let Some((helper, has_operand, negate)) = Self::int_atomic_routine(name.as_str())
            && args.len() == 1 + usize::from(has_operand)
            && let Expr::Var(var_name) = &args[0]
        {
            // Subtraction is the add primitive with the delta negated, so the
            // read-modify-write stays the one atomic implementation. The
            // target's guard (#11834) is part of the one lowering.
            self.compile_int_atomic_var_call(helper, var_name, name.as_str(), args.get(1), negate);
            return;
        }
        // The SUB forms of `push` and its relatives take no named argument, not
        // even one that `|%h` or `|$pair` brings; the METHOD form they become
        // below ignores it, so the operand is looked at first.
        if !suppress_listop_rewrite
            && matches!(name.as_str(), "push" | "unshift" | "append" | "prepend")
        {
            for operand in args
                .iter()
                .skip(1)
                .filter_map(super::deferred_slip::slip_operand)
                .filter(|operand| matches!(operand, Expr::HashVar(_) | Expr::Var(_)))
            {
                self.compile_expr(&Expr::Call {
                    name: Symbol::intern("__mutsu_push_refuse_slipped_named"),
                    args: vec![
                        Expr::Literal(crate::ast::Literal::str(name.resolve().to_string())),
                        args[0].clone(),
                        operand.clone(),
                    ],
                    listop: false,
                });
                self.code.emit(OpCode::Pop);
            }
        }
        // `cas(OUTER::<$x>, ...)`, `cas(f(), ...)`: the container the target
        // answers, held by a temporary.
        if *name == crate::sym!("cas")
            && (args.len() == 2 || args.len() == 3)
            && (Self::cas_target_is_held(&args[0])
                || args.len() == 2 && Self::cas_code_target_is_held(&args[0]))
        {
            let (decl, held) = crate::ast::call_result::bind_container(args[0].clone());
            let mut held_args = args.to_vec();
            held_args[0] = held;
            self.compile_stmt(&decl);
            self.compile_expr(&Expr::Call {
                name: *name,
                args: held_args,
                listop: false,
            });
            return;
        }
        // Rewrite cas($var, ...) -> __mutsu_cas_var($var_name_str, ...)
        if *name == crate::sym!("cas")
            && (args.len() == 2 || args.len() == 3)
            && let Some(var_name) = Self::atomic_target_name(&args[0])
        {
            // `cas` takes any `$target is rw`; `nqp::cas_i` wants a native int.
            self.emit_lenient_atomic_guard(&var_name, false);
            // ADR-0033 Phase 1: `cas($var, * + delta)` is still an un-expanded
            // `WhateverCurry` at this point rather than the built `Lambda`
            // the parser used to produce eagerly — its single placeholder
            // `Expr::Whatever` leaf plays the role `param` played below,
            // without needing a name to match against.
            if args.len() == 2
                && let Expr::WhateverCurry(body, ..) = &args[1]
                && let Expr::Binary {
                    left, op, right, ..
                } = body.as_ref()
                && *op == TokenKind::Plus
                && let delta = match (left.as_ref(), right.as_ref()) {
                    (lhs, rhs) if crate::parser::is_whatever(lhs) => Some(rhs.clone()),
                    (lhs, rhs) if crate::parser::is_whatever(rhs) => Some(lhs.clone()),
                    _ => None,
                }
                && let Some(delta) = delta
            {
                let call_name_idx = self
                    .code
                    .add_constant(Value::str_from("__mutsu_cas_add_var"));
                self.note_atomic_env_sync_target(&var_name, true);
                self.emit_atomic_target(&var_name);
                self.compile_expr(&delta);
                self.code.emit(OpCode::CallFunc {
                    name_idx: call_name_idx,
                    arity: 2,
                    arg_sources_idx: None,
                    literal_native_args: 0,
                    static_arg_types: crate::opcode::StaticArgTypes::NONE,
                });
                return;
            }
            if args.len() == 2
                && let Expr::Lambda { param, body, .. } = &args[1]
            {
                // Skip leading `Stmt::SetLine` statements (inserted by pointy
                // block parsing before the real body statement) so the
                // single-statement delta-shape match below actually fires —
                // mirroring the runtime-side detection in
                // `builtin_cas_var` (src/runtime/builtins_atomic_cas.rs).
                let effective_body: Vec<&Stmt> = body
                    .iter()
                    .filter(|s| !matches!(s, Stmt::SetLine(..)))
                    .collect();
                if effective_body.len() == 1
                    && let Stmt::Expr(Expr::Binary {
                        left, op, right, ..
                    }) = effective_body[0]
                    && *op == TokenKind::Plus
                {
                    let delta = match (left.as_ref(), right.as_ref()) {
                        (Expr::Var(lhs), rhs) if lhs == param => Some(rhs.clone()),
                        (lhs, Expr::Var(rhs)) if rhs == param => Some(lhs.clone()),
                        _ => None,
                    };
                    if let Some(delta) = delta {
                        let call_name_idx = self
                            .code
                            .add_constant(Value::str_from("__mutsu_cas_add_var"));
                        // Same classification as the general `cas` path
                        // below: this delta shape and that path target the
                        // SAME variable depending only on incidental
                        // lambda-body shape, so the write-fold classification
                        // must not diverge between them (see
                        // todo/tickets/cas-delta-lambda-rewrite-is-dead-code.md).
                        self.note_atomic_env_sync_target(&var_name, true);
                        self.emit_atomic_target(&var_name);
                        self.compile_expr(&delta);
                        self.code.emit(OpCode::CallFunc {
                            name_idx: call_name_idx,
                            arity: 2,
                            arg_sources_idx: None,
                            literal_native_args: 0,
                            static_arg_types: crate::opcode::StaticArgTypes::NONE,
                        });
                        return;
                    }
                }
            }
            let call_name_idx = self.code.add_constant(Value::str_from("__mutsu_cas_var"));
            // `cas` WRITES its target, exactly like `⚛++` / `⚛=`. Recording it
            // as a write is what folds the name into `self_mutated`, which is
            // what earns a captured lexical its shared cell — without it a
            // closure created before the `cas` kept a by-value capture and
            // never saw the swap (`my $x = 1; my $o = { $x }; cas $x, $x, 5;
            // $o()` answered 1). The name-keyed legacy lane the old exclusion
            // protected is now guarded by `legacy_atomic_lane_owns`, which
            // makes the capture side decline while that lane is live.
            self.note_atomic_env_sync_target(&var_name, true);
            self.emit_atomic_target(&var_name);
            for arg in &args[1..] {
                self.compile_expr(arg);
            }
            let arity = args.len() as u32; // var_name + remaining args
            self.code.emit(OpCode::CallFunc {
                name_idx: call_name_idx,
                arity,
                arg_sources_idx: None,
                literal_native_args: 0,
                static_arg_types: crate::opcode::StaticArgTypes::NONE,
            });
            return;
        }
        // Rewrite undefine($var) -> $var = Nil
        if *name == crate::sym!("undefine") && args.len() == 1 && !suppress_listop_rewrite {
            // `undefine` is deprecated from 6.d on: record the use (rakudo
            // reports it at exit, "Saw 1 occurrence of deprecated code").
            self.compile_expr(&Expr::Call {
                name: Symbol::intern("__mutsu_deprecated_undefine"),
                args: Vec::new(),
                listop: false,
            });
            self.code.emit(OpCode::Pop);
            // Handle `undefine temp $var`. `temp`/`let` is a statement prefix, so
            // the argument is a `DoStmt(Stmt::Let { .. })`; it used to reach here
            // as `Call("temp", [$var])` only because `temp` was not a term and
            // fell back to being read as a call, which #7954 changed. Both shapes
            // are matched so either parse lands on the same lowering.
            // Emit: LetSave (temp), then $var = Nil
            let inner_var = match &args[0] {
                Expr::DoStmt(stmt) => match stmt.as_ref() {
                    Stmt::Let {
                        name: vname,
                        index: None,
                        value: None,
                        undefine_first: false,
                        nested_lvalue: false,
                        ..
                    } => Some(vname.clone()),
                    _ => None,
                },
                Expr::Call {
                    name: inner_name,
                    args: inner_args,
                    ..
                } if inner_name.as_str() == "temp" && inner_args.len() == 1 => {
                    inner_args[0].container_var_key()
                }
                _ => None,
            };
            {
                if let Some(vname) = inner_var {
                    // Compile: temp $var (LetSave)
                    let let_stmt = Stmt::Let {
                        name: vname.clone(),
                        index: None,
                        value: None,
                        is_temp: true,
                        undefine_first: false,
                        nested_lvalue: false,
                    };
                    self.compile_stmt(&let_stmt);
                    // Then undefine the variable (assign Nil)
                    if vname.starts_with('@') || vname.starts_with('%') {
                        let name_idx = self.variable_name_constant(&vname);
                        self.code.emit(OpCode::UndefineAggregate(name_idx));
                    } else {
                        self.code.emit(OpCode::LoadNil);
                        self.emit_assign_local_or_name(&vname);
                    }
                    return;
                }
            }
            let var_name = args[0].container_var_key();
            if matches!(&args[0], Expr::CodeVar(_)) {
                // undefine &sub -- always dies (subs are immutable)
                self.compile_expr(&args[0]);
                let builtin_name = self
                    .code
                    .add_constant(Value::str("__mutsu_undefine_rvalue".to_string()));
                self.code.emit(OpCode::CallFunc {
                    name_idx: builtin_name,
                    arity: 1,
                    arg_sources_idx: None,
                    literal_native_args: 0,
                    static_arg_types: crate::opcode::StaticArgTypes::NONE,
                });
            } else if let Some(vname) = var_name {
                // For @/% variables, clear in-place so references see the change.
                // A scalar is assigned `Nil`, which leaves its default: its type
                // object, or the value of `is default`.
                if vname.starts_with("@!") || vname.starts_with("%!") {
                    // An attribute lives in its object, not under a name.
                    self.compile_expr(&Expr::AssignExpr {
                        name: vname,
                        expr: Box::new(Expr::ArrayLiteral(Vec::new())),
                        is_bind: false,
                    });
                } else if vname.starts_with('@') || vname.starts_with('%') {
                    let name_idx = self.variable_name_constant(&vname);
                    self.code.emit(OpCode::UndefineAggregate(name_idx));
                } else if vname == "_" {
                    // A loop's topic is the element's own container, which
                    // the block binds as an argument (#25198).
                    self.compile_expr(&super::undefine_target::undefine_call(&args[0]));
                } else {
                    let undefined = super::undefine_target::undefine_variable(&args[0], &vname);
                    self.compile_expr(&undefined);
                }
            } else if !matches!(&args[0], Expr::Literal(_)) {
                self.compile_expr(&super::undefine_target::undefine_call(&args[0]));
            } else {
                // Evaluate the expression and check at runtime whether the
                // result is mutable.  Immutable values (Bool, Int, etc.)
                // must die with "Cannot modify an immutable <Type>".
                self.compile_expr(&args[0]);
                let builtin_name = self
                    .code
                    .add_constant(Value::str("__mutsu_undefine_rvalue".to_string()));
                self.code.emit(OpCode::CallFunc {
                    name_idx: builtin_name,
                    arity: 1,
                    arg_sources_idx: None,
                    literal_native_args: 0,
                    static_arg_types: crate::opcode::StaticArgTypes::NONE,
                });
            }
        }
        // `map BLOCK, $x`: the topic is `$x`'s container (#23413).
        else if !suppress_listop_rewrite
            && let Some(call) = Self::scalar_source_callback(name, args)
        {
            self.compile_expr(&call);
        }
        // `map BLOCK, $a, $b` (two or more list arguments) is `($a, $b).map(BLOCK)`:
        // rakudo's `map(&code, +values)` keeps each argument's container, so the
        // callback's topic aliases `$a` and `$b` (`map { h($_) }, $*OUT, $*ERR`
        // with an `is rw` `h` replaces the handles). The method form already
        // binds a list literal's elements as containers; one implementation
        // serves both forms.
        else if matches!(name.as_str(), "map" | "grep")
            && args.len() >= 3
            && !suppress_listop_rewrite
            // A junction of Callables does not bind the sub's `&code`, so the
            // sub call autothreads over it, while the method form refuses it
            // (#21223); a junction-built first argument keeps the sub call.
            // TODO: a junction held in a variable (`map $j, $a, $b`) still
            // takes the method form; telling the two apart needs the rewrite
            // to check the code argument at run time.
            && !Self::is_junction_constructor(&args[0])
            && !args.iter().any(|arg| {
                Self::is_slip_interpolation_arg(arg)
                    || matches!(
                        arg,
                        Expr::Binary {
                            op: TokenKind::FatArrow,
                            left,
                            ..
                        } if matches!(left.as_ref(), Expr::Literal(lit) if lit.as_str().is_some())
                    )
            })
        {
            let method_call = Expr::MethodCall {
                target: Box::new(Expr::Grouped(Box::new(Expr::ArrayLiteral(
                    args[1..].to_vec(),
                )))),
                name: *name,
                args: vec![args[0].clone()],
                modifier: None,
                quoted: false,
                sugar: false,
            };
            self.compile_expr(&method_call);
        }
        // `flat $a, @b[0]` hands on the containers of its arguments, as
        // `($a, @b[0]).flat` does (#24265).
        else if *name == crate::sym!("flat")
            && args.len() >= 2
            && !suppress_listop_rewrite
            && self.flat_into_own_argument != args.as_ptr() as usize
            && args.iter().any(|arg| {
                matches!(arg.peel_parens(), Expr::Var(_) | Expr::Index { .. })
                    || Self::may_hand_out_container(arg)
            })
            && !args.iter().any(|arg| {
                matches!(
                    arg,
                    Expr::Binary {
                        op: TokenKind::FatArrow,
                        ..
                    }
                )
            })
        {
            self.compile_expr(&Expr::MethodCall {
                target: Box::new(Expr::Grouped(Box::new(Expr::ArrayLiteral(args.to_vec())))),
                name: *name,
                args: Vec::new(),
                modifier: None,
                quoted: false,
                sugar: false,
            });
        }
        // Only an @ argument proves the routine's Positional constraint.
        // Scalar arguments must bind through the core routine (ADR-0044).
        else if matches!(name.as_str(), "shift" | "pop")
            && args.len() == 1
            && matches!(args[0], Expr::ArrayVar(_))
            && !suppress_listop_rewrite
        {
            let method_call = Expr::MethodCall {
                target: Box::new(args[0].clone()),
                name: *name,
                args: Vec::new(),
                modifier: None,
                quoted: false,
                sugar: false,
            };
            self.compile_expr(&method_call);
        }
        // The SUB forms of `push`/`append`/`unshift`/`prepend` take no named
        // arguments: `push @a, a => 52` dies in Rakudo ("Cannot resolve caller
        // push(Array:D, :a(Int))"), whereas the METHOD form that every rewrite
        // below produces ignores one through its implicit `*%_`. Die here
        // rather than let the rewrite drop the argument silently.
        else if matches!(name.as_str(), "push" | "unshift" | "append" | "prepend")
            && !suppress_listop_rewrite
            && args.iter().skip(1).any(|arg| {
                matches!(
                    arg,
                    Expr::Binary {
                        op: TokenKind::FatArrow,
                        left,
                        ..
                    } if matches!(left.as_ref(), Expr::Literal(lit) if lit.as_str().is_some())
                )
            })
        {
            // The exception names the call with the argument types it got, so
            // the arguments are evaluated and handed to the routine that raises
            // it (`__mutsu_push_named_no_match`).
            let mut no_match_args = vec![Expr::Literal(crate::ast::Literal::str(
                name.resolve().to_string(),
            ))];
            no_match_args.extend(args.iter().cloned());
            self.compile_expr(&Expr::Call {
                name: Symbol::intern("__mutsu_push_named_no_match"),
                args: no_match_args,
                listop: false,
            });
        }
        // Rewrite push($obj.attr, val...)/unshift/append/prepend on method call targets.
        // Compile as __mutsu_push_through_accessor($obj, "attr", "push", vals...) so the
        // mutation propagates to all instances sharing the same array container.
        else if args.len() >= 2
            && matches!(name.as_str(), "push" | "unshift" | "append" | "prepend")
            && matches!(&args[0], Expr::MethodCall { args: mc_args, .. } if mc_args.is_empty())
            && !suppress_listop_rewrite
        {
            if let Expr::MethodCall {
                target: mc_target,
                name: mc_name,
                ..
            } = &args[0]
            {
                let builtin_name = Symbol::intern("__mutsu_push_through_accessor");
                let mut new_args: Vec<Expr> = vec![
                    (**mc_target).clone(),
                    Expr::Literal(crate::ast::Literal::str(mc_name.resolve())),
                    Expr::Literal(crate::ast::Literal::str(name.resolve())),
                ];
                for arg in &args[1..] {
                    new_args.push(arg.clone());
                }
                let call = Expr::Call {
                    name: builtin_name,
                    args: new_args,
                    listop: false,
                };
                self.compile_expr(&call);
            }
        }
        // Rewrite push(my @arr, val...)/unshift/append/prepend on an INLINE array
        // declaration -> declare `@arr` in the current scope, then dispatch the
        // method on it. Without this the listop falls through to the generic call,
        // which pushes into a throwaway copy of the fresh array and never writes
        // back, leaving `@arr` empty (`push my @u, 10; say @u` gave `[]`).
        else if args.len() >= 2
            && matches!(name.as_str(), "push" | "unshift" | "append" | "prepend")
            && matches!(&args[0], Expr::DoStmt(s)
                if matches!(s.as_ref(), Stmt::VarDecl { name: vn, .. } if vn.starts_with('@')))
            && !suppress_listop_rewrite
        {
            if let Expr::DoStmt(stmt) = &args[0]
                && let Stmt::VarDecl { name: vn, .. } = stmt.as_ref()
            {
                // Declare `@arr` in the current scope (runs any initializer too),
                // then behave exactly like `push(@arr, val...)`.
                self.compile_stmt(stmt);
                let target = Expr::ArrayVar(vn.trim_start_matches('@').to_string());
                let method_call = Expr::MethodCall {
                    target: Box::new(target),
                    name: *name,
                    args: args[1..].to_vec(),
                    modifier: None,
                    quoted: false,
                    sugar: false,
                };
                self.compile_expr(&method_call);
            }
        }
        // A user/imported `multi push` competes with the core routine, so the
        // rewrites below are suppressed and the call goes through routine
        // dispatch. A subscript first argument (`push(@a[2], 1)`) must still
        // autovivify for the core candidate to have an Array to push into
        // (ADR-0044 D3): vivify an *undefined* slot to `[]` up front and pass
        // the slot's value on. A defined slot (which a user candidate such as
        // `Str $x` can match) is passed through untouched.
        else if suppress_listop_rewrite
            && args.len() >= 2
            && matches!(name.as_str(), "push" | "unshift" | "append" | "prepend")
            && let Expr::Index {
                target,
                index,
                is_positional,
                ..
            } = &args[0]
        {
            let viv = Expr::Binary {
                left: Box::new(args[0].clone()),
                op: TokenKind::SlashSlash,
                right: Box::new(Expr::IndexAssign {
                    target: target.clone(),
                    index: index.clone(),
                    value: Box::new(Expr::BracketArray(Vec::new(), false)),
                    is_positional: *is_positional,
                    spelling: Default::default(),
                }),
                form: Default::default(),
            };
            let mut new_args = args.to_vec();
            new_args[0] = viv;
            self.compile_expr_call_inner(name, &new_args, true);
        }
        // Rewrite push(@arr, val...)/unshift(@arr, val...)/append/prepend/splice -> @arr.method(val...).
        // With no value the call still vivifies: `push $u` leaves `[]` in `$u`.
        // A type object (`push(Any, 1)`) is refused by the method, which knows
        // that no variable holds it.
        else if !args.is_empty()
            && match name.as_str() {
                "splice" => matches!(args[0], Expr::ArrayVar(_)),
                "push" | "unshift" | "append" | "prepend" => {
                    matches!(
                        args[0],
                        Expr::ArrayVar(_) | Expr::Var(_) | Expr::Index { .. }
                    ) || matches!(&args[0], Expr::BareWord(ty) if crate::known_types::is_known_type_constraint(ty))
                }
                _ => false,
            }
            && !suppress_listop_rewrite
        {
            // `push %h<key>, ...` / `push @a[2], ...` is the method call on the
            // slot: the method form autovivifies a missing slot with the
            // container's own element type (`has Array[Dist] %!h`) and writes a
            // nested slot back (`push %h<a><b>, 1, 2`) (#16115).
            let method_call = Expr::MethodCall {
                target: Box::new(args[0].clone()),
                name: *name,
                args: args[1..].to_vec(),
                modifier: None,
                quoted: false,
                sugar: false,
            };
            self.compile_expr(&method_call);
        }
        // sink: evaluate the expression (including calling blocks), discard result, push Nil
        else if *name == crate::sym!("sink") && args.len() == 1 {
            let target = match &args[0] {
                // ADR-0048 Phase 2: `sink {}` does not take a signature in
                // raku. A bare `{ $^c }` argument was parsed (before this
                // point) directly into `AnonSubParams` with the placeholder
                // already consumed as that closure's own parameter — mirror
                // the plain `AnonSub` arm (both route through `DoBlock`,
                // which rejects a stray placeholder in its body) instead of
                // falling to the generic `_` arm, which would compile it as a
                // genuine arity-N closure and merely sink the closure *value*
                // itself.
                Expr::AnonSub { body, .. } | Expr::AnonSubParams { body, .. } => {
                    // sink { ... } -- execute the block body inline via do block.
                    // Re-hosted user braces, so the node keeps that block's
                    // identity (GH-7635).
                    Expr::DoBlock {
                        body: body.clone(),
                        label: None,
                        origin: crate::ast::DoBlockOrigin::SourceBlock,
                    }
                }
                expr => expr.clone(),
            };
            // `target.sink`, discard, push Nil. The prefix is an explicit sink
            // request, as the `.sink` method is: a Seq held in a variable runs
            // (`my $s = gather {...}; sink $s` -- a bare `$s;` statement leaves
            // it alone), a user iterator's own `sink-all` is called (#17628),
            // an unhandled Failure throws and a user `sink` method runs. So
            // for the value of a block.
            let method_call = Expr::MethodCall {
                target: Box::new(target),
                name: Symbol::intern("sink"),
                args: Vec::new(),
                modifier: None,
                quoted: false,
                sugar: false,
            };
            self.compile_expr(&method_call);
            self.code.emit(OpCode::Pop);
            self.code.emit(OpCode::LoadNil);
        }
        // ADR-0048 Phase 2: `start {}` does not take a signature in raku. A
        // bare `{ $^c }` argument was parsed (before this point) directly
        // into `AnonSubParams` with the placeholder already consumed as that
        // closure's own parameter, so `placeholder_body_kind_expr` never
        // sees a `start`-shaped body to classify. Detect the same shape here
        // instead — `body` still literally contains the caret reference, so
        // re-deriving it with `collect_unattached_placeholders` reconstructs
        // the signal `make_anon_sub` used at parse time — and die immediately
        // rather than falling through to the generic `CallFunc` path below,
        // which would otherwise compile it as a genuine arity-N closure and
        // hand it to a thread. Only fires when a placeholder is actually
        // present; a normal `start { ... }` (no placeholder, or an explicit
        // `sub { ... }`/named closure argument, which stays `Expr::AnonSub`/
        // some other shape) falls through unchanged.
        else if *name == crate::sym!("start")
            && args.len() == 1
            && let Expr::AnonSubParams { body, .. } = &args[0]
            && self.emit_block_placeholder_die(body)
        {
        }
        // quietly: suppress warnings raised while evaluating the expression, but
        // run it INLINE in the current scope (so `quietly my $x = ...` leaks $x),
        // unlike the `quietly(&block)` builtin which runs the block in its own
        // frame. The guarded warn still resumes in place with its resume value.
        else if *name == crate::sym!("quietly") && args.len() == 1 {
            match &args[0] {
                Expr::AnonSub { body, .. } | Expr::AnonSubParams { body, .. } => {
                    // `quietly { ... }` -- run the block body inline as a
                    // do-block. Re-hosted user braces, so the node keeps that
                    // block's identity (GH-7635).
                    self.code.emit(OpCode::WarnSuppressPush);
                    let do_block = Expr::DoBlock {
                        body: body.clone(),
                        label: None,
                        origin: crate::ast::DoBlockOrigin::SourceBlock,
                    };
                    self.compile_expr(&do_block);
                    self.code.emit(OpCode::WarnSuppressPop);
                }
                _ => {
                    self.code.emit(OpCode::WarnSuppressPush);
                    self.compile_expr(&args[0]);
                    self.code.emit(OpCode::WarnSuppressPop);
                }
            }
        }
        // Rewrite indir($path, { ... }) body into a callable block value so
        // call_function("indir", ...) can execute it after switching $*CWD.
        else if *name == crate::sym!("indir") && args.len() >= 2 {
            let mut rewritten_args = args.to_vec();
            if let Expr::Block(body) = &rewritten_args[1] {
                rewritten_args[1] = make_anon_sub(body.clone());
            }
            let arity = rewritten_args.len() as u32;
            let arg_sources_idx = self.add_arg_sources_constant(&rewritten_args);
            for arg in &rewritten_args {
                self.compile_call_arg(arg);
            }
            let name_idx = self.code.add_constant(Value::str(name.resolve()));
            let static_arg_types = self.static_arg_types(*name, &rewritten_args);
            self.code.emit(OpCode::CallFunc {
                name_idx,
                arity,
                arg_sources_idx,
                literal_native_args: self.literal_native_args_mask(name, &rewritten_args),
                static_arg_types,
            });
        }
        // Rewrite cas($target, $expected, $new)
        else if *name == crate::sym!("cas") && args.len() == 3 {
            // For array element CAS: cas(@arr[idx], $expected, $new)
            // Emit __mutsu_cas_array_elem("@arr_name", @arr, idx, expected, new):
            // the name picks the shared lane, the read the frame's own binding
            // (see `Interpreter::atomic_elem_cell`).
            if let Expr::Index { target, index, .. } = &args[0]
                && let Some(arr_name) = target.container_var_key().filter(|k| k.starts_with('@'))
            {
                // `cas` takes any element; `nqp::cas_i` wants a native integer.
                self.emit_lenient_atomic_guard(&arr_name, true);
                let call_name_idx = self
                    .code
                    .add_constant(Value::str_from("__mutsu_cas_array_elem"));
                let name_idx = self.code.add_constant(Value::str(arr_name));
                self.code.emit(OpCode::LoadConst(name_idx));
                self.compile_expr(target);
                self.compile_expr(index);
                self.compile_expr(&args[1]);
                self.compile_expr(&args[2]);
                self.code.emit(OpCode::CallFunc {
                    name_idx: call_name_idx,
                    arity: 5,
                    arg_sources_idx: None,
                    literal_native_args: 0,
                    static_arg_types: crate::opcode::StaticArgTypes::NONE,
                });
            }
            // Accessor CAS: cas($obj.attr, $expected, $new) swaps the attribute
            // cell atomically: __mutsu_cas_attr(obj, "attr", expected, new)
            else if let Expr::MethodCall {
                target,
                name: method,
                args: method_args,
                modifier: None,
                quoted: false,
                ..
            } = &args[0]
                && method_args.is_empty()
            {
                let call_name_idx = self.code.add_constant(Value::str_from("__mutsu_cas_attr"));
                self.compile_expr(target);
                let attr_idx = self.code.add_constant(Value::str(method.resolve()));
                self.code.emit(OpCode::LoadConst(attr_idx));
                self.compile_expr(&args[1]);
                self.compile_expr(&args[2]);
                self.code.emit(OpCode::CallFunc {
                    name_idx: call_name_idx,
                    arity: 4,
                    arg_sources_idx: None,
                    literal_native_args: 0,
                    static_arg_types: crate::opcode::StaticArgTypes::NONE,
                });
            }
            // Multi-dim array element CAS: cas(@arr[d1;d2;...], $expected, $new)
            else if let Expr::MultiDimIndex {
                target, dimensions, ..
            } = &args[0]
                && let Some(arr_name) = target.container_var_key().filter(|k| k.starts_with('@'))
            {
                // Pass dimensions as a list:
                //   __mutsu_cas_array_multidim("@arr", @arr, [d1,d2,...], expected, new)
                let call_name_idx = self
                    .code
                    .add_constant(Value::str_from("__mutsu_cas_array_multidim"));
                let name_idx = self.code.add_constant(Value::str(arr_name));
                self.code.emit(OpCode::LoadConst(name_idx));
                self.compile_expr(target);
                // Build the dimensions as a list
                for dim in dimensions {
                    self.compile_expr(dim);
                }
                let dim_count = dimensions.len() as u32;
                self.code.emit(OpCode::MakeArray(dim_count));
                self.compile_expr(&args[1]);
                self.compile_expr(&args[2]);
                self.code.emit(OpCode::CallFunc {
                    name_idx: call_name_idx,
                    arity: 5,
                    arg_sources_idx: None,
                    literal_native_args: 0,
                    static_arg_types: crate::opcode::StaticArgTypes::NONE,
                });
            } else {
                let assign_stmt = match &args[0] {
                    Expr::Var(target_name) => Some(Stmt::Assign {
                        name: target_name.clone(),
                        expr: args[2].clone(),
                        op: AssignOp::Assign,
                        target_is_sigilless: false,
                    }),
                    Expr::Index {
                        target,
                        index,
                        is_positional,
                        ..
                    } => Some(Stmt::Expr(Expr::IndexAssign {
                        target: target.clone(),
                        index: index.clone(),
                        value: Box::new(args[2].clone()),
                        is_positional: *is_positional,
                        spelling: Default::default(),
                    })),
                    _ => None,
                };
                if let Some(assign_stmt) = assign_stmt {
                    let seen_name = format!("__mutsu_cas_seen_{}", super::compile_session::mint());
                    let cas_expr = Expr::desugar_block(vec![
                        Stmt::VarDecl {
                            marks: Default::default(),
                            anonymous: false,
                            name: seen_name.clone(),
                            expr: args[0].clone(),
                            type_constraint: None,
                            is_state: false,
                            is_our: false,
                            is_dynamic: false,
                            is_export: false,
                            export_tags: Vec::new(),
                            custom_traits: Vec::new(),
                            has_initializer: false,
                            constant: None,
                            bind: None,
                            where_constraint: None,
                        },
                        Stmt::If {
                            cond: Expr::Binary {
                                left: Box::new(Expr::Var(seen_name.clone())),
                                op: TokenKind::EqEqEq,
                                right: Box::new(args[1].clone()),
                                form: Default::default(),
                            },
                            then_branch: vec![assign_stmt],
                            else_branch: vec![],
                            binding_var: None,
                            is_statement_modifier: false,
                            is_unless: false,
                            with_kind: None,
                        },
                        Stmt::Expr(Expr::Var(seen_name)),
                    ]);
                    self.compile_expr(&cas_expr);
                } else {
                    self.emit_plain_call(name, args);
                }
            }
        }
        // Rewrite cas($var, &fn) to assignment expression:
        // $var = fn($var)
        else if *name == crate::sym!("cas") && args.len() == 2 {
            let var_name = Self::atomic_target_name(&args[0]);
            if let Some(vname) = var_name {
                // ADR-0033 Phase 1: see the sibling fast path above — a
                // `cas($var, * + delta)` argument is still an un-expanded
                // `WhateverCurry` here.
                if let Expr::WhateverCurry(body, ..) = &args[1]
                    && let Expr::Binary {
                        left, op, right, ..
                    } = body.as_ref()
                    && *op == TokenKind::Plus
                    && let delta = match (left.as_ref(), right.as_ref()) {
                        (Expr::Whatever, rhs) => Some(rhs.clone()),
                        (lhs, Expr::Whatever) => Some(lhs.clone()),
                        _ => None,
                    }
                    && let Some(delta) = delta
                {
                    let atomic_add = Expr::Call {
                        name: Symbol::intern("__mutsu_cas_add_var"),
                        args: vec![Expr::Literal(crate::ast::Literal::str(vname)), delta],
                        listop: false,
                    };
                    self.compile_expr(&atomic_add);
                    return;
                }
                if let Expr::Lambda { param, body, .. } = &args[1]
                    && let [
                        Stmt::Expr(Expr::Binary {
                            left, op, right, ..
                        }),
                    ] = body.as_slice()
                    && *op == TokenKind::Plus
                {
                    let delta = match (left.as_ref(), right.as_ref()) {
                        (Expr::Var(lhs), rhs) if lhs == param => Some(rhs.clone()),
                        (lhs, Expr::Var(rhs)) if rhs == param => Some(lhs.clone()),
                        _ => None,
                    };
                    if let Some(delta) = delta {
                        let atomic_add = Expr::Call {
                            name: Symbol::intern("__mutsu_cas_add_var"),
                            args: vec![Expr::Literal(crate::ast::Literal::str(vname)), delta],
                            listop: false,
                        };
                        self.compile_expr(&atomic_add);
                        return;
                    }
                }
                let assign_expr = Expr::AssignExpr {
                    name: vname,
                    expr: Box::new(Expr::CallOn {
                        target: Box::new(args[1].clone()),
                        args: vec![args[0].clone()],
                    }),
                    is_bind: false,
                };
                self.compile_expr(&assign_expr);
            } else if let Expr::Index {
                target,
                index,
                is_positional,
                spelling,
                ..
            } = &args[0]
                && matches!(
                    target.as_ref(),
                    Expr::ArrayVar(n) | Expr::HashVar(n) if n.starts_with(['!', '.'])
                )
            {
                // `cas(@!buckets[$i], &code)` / `cas(%!h{$k}, &code)`: an
                // element of an *attribute*. The celled atomic store below is
                // keyed by a lexical name, which an attribute does not have, so
                // the swap never reached the attribute (Prometheus::Client's
                // histogram buckets stayed 0). Write the element through the
                // ordinary element assignment instead: `elem = code(elem)`.
                let assign = Expr::IndexAssign {
                    target: target.clone(),
                    index: index.clone(),
                    value: Box::new(Expr::CallOn {
                        target: Box::new(args[1].clone()),
                        args: vec![args[0].clone()],
                    }),
                    is_positional: *is_positional,
                    spelling: *spelling,
                };
                self.compile_expr(&assign);
            } else if let Expr::Index { target, index, .. } = &args[0]
                && let Some(hash_name) = match target.as_ref() {
                    Expr::HashVar(n) => Some(format!("%{}", n)),
                    Expr::Var(n) if n.starts_with('%') => Some(n.clone()),
                    _ => None,
                }
            {
                // cas(%hash{key}, &code) -> __mutsu_cas_hash_elem("%hash", %hash, key, code)
                let call_name_idx = self
                    .code
                    .add_constant(Value::str_from("__mutsu_cas_hash_elem"));
                let name_idx = self.code.add_constant(Value::str(hash_name));
                self.code.emit(OpCode::LoadConst(name_idx));
                self.compile_expr(target);
                self.compile_expr(index);
                self.compile_expr(&args[1]);
                self.code.emit(OpCode::CallFunc {
                    name_idx: call_name_idx,
                    arity: 4,
                    arg_sources_idx: None,
                    literal_native_args: 0,
                    static_arg_types: crate::opcode::StaticArgTypes::NONE,
                });
            } else if let Expr::Index { target, index, .. } = &args[0]
                && let Some(arr_name) = target.container_var_key().filter(|k| k.starts_with('@'))
            {
                // cas(@arr[idx], &code) -> __mutsu_cas_array_elem_code("@arr", @arr, idx, code)
                let call_name_idx = self
                    .code
                    .add_constant(Value::str_from("__mutsu_cas_array_elem_code"));
                let name_idx = self.code.add_constant(Value::str(arr_name));
                self.code.emit(OpCode::LoadConst(name_idx));
                self.compile_expr(target);
                self.compile_expr(index);
                self.compile_expr(&args[1]);
                self.code.emit(OpCode::CallFunc {
                    name_idx: call_name_idx,
                    arity: 4,
                    arg_sources_idx: None,
                    literal_native_args: 0,
                    static_arg_types: crate::opcode::StaticArgTypes::NONE,
                });
            } else if let Expr::MultiDimIndex {
                target, dimensions, ..
            } = &args[0]
                && let Some(arr_name) = target.container_var_key().filter(|k| k.starts_with('@'))
            {
                // cas(@arr[d1;d2], &code) ->
                //   __mutsu_cas_array_multidim_code("@arr", @arr, [d1,d2,...], code)
                let call_name_idx = self
                    .code
                    .add_constant(Value::str_from("__mutsu_cas_array_multidim_code"));
                let name_idx = self.code.add_constant(Value::str(arr_name));
                self.code.emit(OpCode::LoadConst(name_idx));
                self.compile_expr(target);
                for dim in dimensions {
                    self.compile_expr(dim);
                }
                self.code.emit(OpCode::MakeArray(dimensions.len() as u32));
                self.compile_expr(&args[1]);
                self.code.emit(OpCode::CallFunc {
                    name_idx: call_name_idx,
                    arity: 4,
                    arg_sources_idx: None,
                    literal_native_args: 0,
                    static_arg_types: crate::opcode::StaticArgTypes::NONE,
                });
            } else {
                self.emit_plain_call(name, args);
            }
        } else {
            // Rewrite VAR($var)/VAR(@var)/VAR(%var)/VAR(&var) -> $var.VAR, etc.
            if *name == crate::sym!("VAR")
                && args.len() == 1
                && matches!(
                    args[0],
                    Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_) | Expr::CodeVar(_)
                )
            {
                let method_call = Expr::MethodCall {
                    target: Box::new(args[0].clone()),
                    name: Symbol::intern("VAR"),
                    args: Vec::new(),
                    modifier: None,
                    quoted: false,
                    sugar: false,
                };
                self.compile_expr(&method_call);
                return;
            }
            // Check for capture slip args (|c)
            let has_slip = args.iter().any(Self::is_slip_interpolation_arg);
            if has_slip && crate::lvalue_call::classify(name.as_str(), args).is_some() {
                // `f() = |@b`: the assigned value is one Slip, not arguments.
                let whole = |arg: &Expr| match arg {
                    slip if Self::is_slip_interpolation_arg(slip) => {
                        Expr::Grouped(Box::new(slip.clone()))
                    }
                    _ => arg.clone(),
                };
                self.compile_expr(&Expr::Call {
                    name: *name,
                    args: args.iter().map(whole).collect(),
                    listop: false,
                });
            } else if has_slip {
                // `|EXPR` interpolates into the argument list: MakeSlip builds
                // the Slip and CallFunc spreads it, so any number of `|` args mix
                // freely with the other arguments.
                // ADR-0054: `arg_sources_idx` records the `|` positions
                // (alongside any other args' rw sources) instead of being
                // forced to None -- CallFunc's dispatch
                // (`spread_call_args_by_syntax`) spreads exactly these
                // positions, not every Slip-shaped runtime value.
                let arg_sources_idx = self.add_arg_sources_constant(args);
                let positional_indices = Self::arg_positional_indices(args);
                let callee_name = name.resolve();
                // A slip flattens once the arguments after it ran (#19135).
                let deferred_slips = Self::deferred_slips(args);
                self.expect_late_writes_in(args);
                for (i, arg) in args.iter().enumerate() {
                    if self.compile_deferred_slip(&deferred_slips, i, arg) {
                        continue;
                    }
                    if let Expr::Unary {
                        op: TokenKind::Pipe,
                        expr,
                        ..
                    } = arg
                    {
                        self.compile_slip_operand(expr);
                        self.code.emit(OpCode::MakeSlip);
                        self.mark_slip_arg(arg, i, |c| crate::opcode::RwArgCallee::Named {
                            name_idx: c.code.add_constant(Value::str(callee_name.to_string())),
                        });
                    } else {
                        self.compile_named_callee_arg(
                            Some(&callee_name),
                            positional_indices[i],
                            arg,
                            false,
                        );
                        if Self::may_hand_out_container(arg) {
                            self.mark_arg_as_rw_container_candidate(
                                &callee_name,
                                positional_indices[i]
                                    .unwrap_or(crate::opcode::RWARG_POSITIONAL_UNKNOWN),
                                arg,
                            );
                        }
                    }
                }
                if deferred_slips.is_empty() {
                    let operands: Vec<&Expr> = args.iter().collect();
                    self.reread_late_written_operands(&operands, |c, arg, _| {
                        c.compile_call_arg(arg)
                    });
                }
                self.emit_deferred_slip_args(&deferred_slips, args, |c| {
                    crate::opcode::RwArgCallee::Named {
                        name_idx: c.code.add_constant(Value::str(callee_name.to_string())),
                    }
                });
                let name_idx = self.code.add_constant(Value::str(name.resolve()));
                if let Some(chain_idx) = self.lexical_import_chain_idx(*name) {
                    self.code.emit(OpCode::LexImportCall { chain_idx });
                } else {
                    self.register_late_import_fallback(*name);
                }
                let static_arg_types = self.static_arg_types(*name, args);
                self.note_coercer_argument(*name, args);
                self.code.emit(OpCode::CallFunc {
                    name_idx,
                    arity: args.len() as u32,
                    arg_sources_idx,
                    literal_native_args: self.literal_native_args_mask(name, args),
                    static_arg_types,
                });
            } else if self.try_compile_list_assign_rhs_op(*name, args) {
                // `my ($a, $b) = EXPR`'s right-hand side (`destructure_lane.rs`).
            } else {
                let arity = args.len() as u32;
                let arg_sources_idx = self.add_arg_sources_constant(args);
                // A closure LITERAL passed as a call argument escapes: the callee
                // may store it (`register { $c++ }`), and the caller cannot tell.
                // So the captured-and-mutated locals it names must become shared
                // `ContainerRef` cells. See `is_closure_literal_arg` for why only
                // the literal, and not the whole argument list, is marked (this
                // replaces the old `start`-only allowlist).
                let is_start = name.as_str() == "start";
                // See `suppress_multidim_bind_ref_arg`: this synthetic helper
                // (the parser's wrapper for a plain `my (...) = EXPR`
                // list-assignment RHS) must receive a plain decontainerized
                // read, never an `is rw`-style aliasing bind, so a
                // `MultiDimIndex` argument does not promote the source
                // container's leaves to shared cells as a read side effect.
                let is_list_assign_rhs_helper = name.as_str() == "__mutsu_list_assign_rhs";
                // Literal named args (`:key(val)` / `key => val` with a
                // compile-time-known key) travel out-of-band: only the VALUE
                // is compiled, and (position, key) goes into a NamedArgsSpec,
                // so the call site never boxes a Pair. Constant pairs
                // (`:flag`) stay in-band — loading them is a plain Arc bump,
                // and the synthetic callsite-line marker must remain an
                // in-band pair for `peek_callsite_line`.
                let mut named_entries: Vec<crate::opcode::NamedArgEntry> = Vec::new();
                // ADR-20111: (position, op index) of each positional argument
                // that is directly the result of a call.
                let mut call_result_args: Vec<(usize, usize)> = Vec::new();
                // A call a lexical import may answer (ADR-8751) keeps its named
                // arguments in-band: `LexImportCall` hands the stack to a code
                // object, which takes the pairs as they are.
                let lex_import_chain = self.lexical_import_chain_idx(*name);
                if lex_import_chain.is_none() {
                    self.register_late_import_fallback(*name);
                }
                // The listop form of the same rule the method form gets in
                // `expr_method.rs`: `map { $_ = 5 }, 1, 2` binds the callback's
                // implicit topic to a bare item, which raku refuses to assign
                // to. See `CompiledCode::immutable_topic`.
                let immutable_topic_cb = args.len() >= 2
                    && matches!(name.as_str(), "map" | "grep")
                    && Self::is_bare_block_arg(&args[0])
                    && args[1..].iter().all(Self::for_iterable_yields_bare_items);
                let positional_indices = Self::arg_positional_indices(args);
                // ADR-0067, the E6 producer: an lvalue method call whose
                // INVOCANT is itself a bare attribute-accessor read
                // (`$c.v.snitch = 9`) must hand the callee the attribute's
                // container, not a copy of its value.
                let accessor_ref_invocant = Self::lvalue_invocant_wants_accessor_ref(*name, args);
                // `f(...) = v`: the call runs before `v`, so `v` changes none
                // of its operands.
                let assigned_call = Self::call_run_before_value(*name, args);
                if assigned_call.is_none() {
                    self.expect_late_writes_in(args);
                }
                let adverb_stash = (*name
                    == crate::sym!(crate::ast::subscript_adverb::SUBSCRIPT_ADVERB_FN))
                .then(|| args.first())
                .flatten()
                .filter(|target| matches!(target, Expr::PseudoStash(_)));
                for (i, arg) in args.iter().enumerate() {
                    if let Some(stash) = adverb_stash {
                        if i == 0 {
                            self.compile_adverb_target(stash);
                            continue;
                        }
                        if i == 2 {
                            self.complete_adverb_target(stash);
                        }
                    }
                    if let Some((form, value)) = assigned_call
                        && i == value
                    {
                        self.emit_assigned_eval_site();
                        self.code.emit(OpCode::RunAssignedCall(form));
                        self.mark_assigned_call_site(*name, args);
                    }
                    let cells = name.with_str(|name| self.routine_argument_source(name, arg));
                    let arg = cells.as_ref().unwrap_or(arg);
                    // `start` keeps marking EVERY argument escaping, exactly as
                    // before; other calls mark only a closure literal.
                    let value_expr = Self::unwrap_named_arg_value(arg);
                    let escaping_args = is_start || Self::is_closure_literal_arg(value_expr);
                    // The parser's callsite-line marker (`f()`) stays an
                    // in-band constant Pair, as on the `&code()` path: as an
                    // out-of-band named entry it turned every parenthesized
                    // zero-argument call into `CallFuncNamed`, which shuts the
                    // positional light and TRIR doors (#18080). Those doors
                    // read the line off the in-band marker and pop it.
                    if lex_import_chain.is_none()
                        && let Some(marker) = Self::callsite_line_marker_const(arg)
                    {
                        let idx = self.code.add_constant(marker);
                        self.code.emit(OpCode::LoadConst(idx));
                        continue;
                    }
                    if let Expr::Binary {
                        op: TokenKind::FatArrow,
                        left,
                        right,
                        ..
                    } = arg
                        && lex_import_chain.is_none()
                        && let Expr::Literal(lit) = left.as_ref()
                        && let crate::ast::LitView::Str(key) = lit.view()
                        && !self.named_value_needs_pair(right, &args[i + 1..])
                    {
                        // `k => item($x)` hands on the container of `$x`.
                        let right = Self::ungrouped_variable(
                            Self::container_behind_item(right).unwrap_or(right),
                        );
                        let key_idx = self.code.add_constant(Value::str(key.to_string()));
                        // A fat-arrow value naming a scalar carries its
                        // container, even when a later argument writes to it
                        // before the call. When a later argument can write
                        // anything, the out-of-band named lane captures that
                        // cell here, as MakePair does for an in-band argument;
                        // a VarRef's inner value is only a snapshot of this
                        // point in argument evaluation. When none can, the
                        // value read here is the value at the call, and the
                        // site tags it only where it builds the Pair
                        // (`take_named_value_tail`).
                        let later_writes = args[i + 1..]
                            .iter()
                            .any(|later| !Self::cannot_write_variables(later));
                        let captured_scalar = later_writes
                            .then(|| Self::scalar_container_alias_name(right))
                            .flatten()
                            .filter(|_| !self.is_readonly_param_operand(right));
                        if let Some(source) = captured_scalar {
                            self.register_container_ref_capture_if_free(source);
                        }
                        let before = self.code.ops.len();
                        self.compile_named_value(right, escaping_args);
                        let wrap = if captured_scalar.is_some() {
                            self.code.emit(OpCode::CaptureRwArgCell);
                            None
                        } else {
                            // A readonly parameter is a value: the site hands
                            // out no container for it.
                            self.take_named_value_tail(before, right)
                                .filter(|_| !self.is_readonly_param_operand(right))
                        };
                        // ADR-0067's argument producer for a named argument
                        // (`f(:$!a)` into `:$a! is rw`, #20421).
                        if accessor_ref_invocant.is_none()
                            && (Self::may_hand_out_container(right)
                                || Self::is_element_method_call(right))
                        {
                            self.mark_arg_as_rw_container_candidate(
                                name.as_str(),
                                crate::opcode::RWARG_NAMED,
                                right,
                            );
                        }
                        named_entries.push(crate::opcode::NamedArgEntry {
                            pos: i as u32,
                            sym: Symbol::intern(key),
                            key: key.to_string(),
                            key_idx,
                            wrap,
                            readonly: false,
                        });
                    } else {
                        self.pending_immutable_topic_block = immutable_topic_cb && i == 0;
                        // ADR-0067's argument producer for the parser-rewritten
                        // lvalue/incdec spellings, whose real callee is argument
                        // 0 (a literal name) and whose real arguments are the
                        // list literal at argument 1.
                        self.pending_rw_arg_list_callee =
                            Self::relayed_rw_arg_callee(*name, args, i);
                        self.pending_named_arg_list = Self::is_lvalue_call_arg_list(*name, args, i);
                        self.suppress_multidim_bind_ref_arg = is_list_assign_rhs_helper;
                        // The shape test is repeated here so the common
                        // argument pays no `Symbol::resolve` allocation.
                        let callee = (accessor_ref_invocant.is_none()
                            && (matches!(Self::peel_assign_parens(arg), Expr::Index { .. })
                                || self.may_choose_container(arg)
                                || Self::is_assigned_arg(arg, false)))
                        .then(|| name.resolve());
                        self.compile_named_callee_arg(
                            callee.as_deref(),
                            positional_indices[i],
                            arg,
                            escaping_args,
                        );
                        // `pair($key, $value)` binds the value's container.
                        if i == 1
                            && *name == crate::sym!("pair")
                            && Self::scalar_container_alias_name(arg).is_some()
                            && !self.is_readonly_param_operand(arg)
                        {
                            self.code.emit(OpCode::CaptureRwArgCell);
                        }
                        if matches!(arg, Expr::Call { .. })
                            && let Some(ip) = self.arg_call_func_ip()
                        {
                            call_result_args.push((i, ip));
                        }
                        self.pending_rw_arg_list_callee = None;
                        self.pending_named_arg_list = false;
                        self.pending_immutable_topic_block = false;
                        if i == 0
                            && let Some(outer_method) = accessor_ref_invocant.as_ref()
                        {
                            self.mark_trailing_method_call_as_lvalue_invocant_ref(
                                outer_method.as_deref(),
                            );
                        } else if accessor_ref_invocant.is_none()
                            && Self::may_hand_out_container(arg)
                        {
                            // ADR-0067's argument producer. Skipped entirely for
                            // an lvalue *invocant* call, whose argument 0 the E6
                            // producer above already marks and whose remaining
                            // arguments belong to the inner method, not to this
                            // synthetic helper's signature. The shape test is
                            // repeated here so the common argument pays no
                            // `Symbol::resolve` allocation.
                            self.mark_arg_as_rw_container_candidate(
                                name.as_str(),
                                positional_indices[i].unwrap_or(i as u32),
                                arg,
                            );
                        }
                    }
                }
                if assigned_call.is_none() {
                    let operands: Vec<&Expr> = args.iter().collect();
                    self.reread_late_written_operands(&operands, |c, arg, _| {
                        c.compile_call_arg(arg)
                    });
                }
                let name_idx = self.code.add_constant(Value::str(name.resolve()));
                if let Some(chain_idx) = lex_import_chain {
                    self.code.emit(OpCode::LexImportCall { chain_idx });
                }
                if named_entries.is_empty() {
                    let static_arg_types = self.static_arg_types(*name, args);
                    self.note_coercer_argument(*name, args);
                    self.note_numifying_call(name.as_str(), args);
                    self.code.emit(OpCode::CallFunc {
                        name_idx,
                        arity,
                        arg_sources_idx,
                        // Safe here precisely because no named arg was
                        // extracted: the stack positions still match `args`
                        // one-for-one. The `CallFuncNamed` branch below leaves
                        // the mask at 0 -- named values travel out-of-band, so
                        // an `args` index is not a stack position there.
                        literal_native_args: self.literal_native_args_mask(name, args),
                        static_arg_types,
                    });
                    self.mark_assigned_call_site(*name, args);
                    self.mark_owed_arg_sites(&call_result_args, arity);
                } else {
                    let spec_idx = self
                        .code
                        .add_named_arg_spec(crate::opcode::NamedArgsSpec::new(named_entries));
                    let static_arg_types = self.static_arg_types(*name, args);
                    self.code.emit(OpCode::CallFuncNamed {
                        name_idx,
                        arity,
                        spec_idx,
                        arg_sources_idx,
                        literal_native_args: 0,
                        // True only when the sole "named" argument is the
                        // parser's callsite-line marker (`f()`): a real named
                        // argument makes the call a run-time one.
                        static_arg_types,
                    });
                }
            }
        }
    }
}
