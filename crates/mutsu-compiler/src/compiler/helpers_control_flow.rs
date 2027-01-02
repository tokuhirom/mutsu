use super::*;
use crate::ast::CallArg;
use crate::opcode::SucceedReach;
use std::sync::Arc;

impl Compiler {
    /// Whether a routine without a signature and with the body `body` takes an
    /// implicit `*@_` or `*%_`: it reads or writes one itself that is not a
    /// variable around it, or redeclares it (`sub f { my @_ }`, which rakudo
    /// calls a redeclaration of the parameter).
    // Cost: O(n), n = size of the body outside nested blocks.
    pub(super) fn takes_implicit_slurpy(
        body: &[Stmt],
        outer_args: crate::ast::parsed::OuterArgs,
    ) -> bool {
        let (positional, named) = crate::ast::implicit_args::auto_signature_uses(body);
        (positional && !outer_args.array)
            || (named && !outer_args.hash)
            || crate::ast::implicit_args::declares_args(body, "@_")
            || crate::ast::implicit_args::declares_args(body, "%_")
    }

    /// Bind the duplicated `if` condition on the stack as the branch's own
    /// `@_` (flattened, like a `*@_` slurpy). The branch is a block with its
    /// own `@_`, so the enclosing routine's `@_` is saved first and must be
    /// put back with [`Compiler::emit_if_args_restore`] when the branch ends:
    /// `sub f { if 1 { say @_ }; say @_ }; f(5, 6)` prints `[1]` then `[5 6]`.
    /// Stack: `[cond] → []`; returns the slot holding the saved `@_`.
    pub(super) fn emit_if_args_bind(&mut self, cond: &Expr) -> u32 {
        let saved = self.emit_args_save();
        self.emit_block_args_bind(cond);
        saved
    }

    /// `@_ := *@_` of the value on the stack, which `source` computed: the
    /// arguments of a block that gets this one value. What a scalar or an
    /// element holds is one argument, as in a call.
    // Cost: O(1) to emit.
    pub(super) fn emit_block_args_bind(&mut self, source: &Expr) {
        let item = match source.peel_parens() {
            // The hidden scalar of a `with` holds whatever its condition gave.
            Expr::Var(name) => !crate::with_desugar::is_tmp_name(name),
            Expr::Index { index, .. } => super::assigned_element::is_single_subscript(index),
            _ => false,
        };
        if item {
            self.code.emit(OpCode::Itemize);
        }
        let bare = self.is_bare_source(source);
        self.code.emit(OpCode::FlattenSlurpy { bare });
        self.emit_rebind_args();
    }

    /// Keep the enclosing `@_` for [`Self::emit_if_args_restore`].
    // Cost: O(1) to emit.
    pub(super) fn emit_args_save(&mut self) -> u32 {
        let saved = self.alloc_fresh_local(&format!("__mutsu_if_outer_args_{}", self.tmp_counter));
        self.tmp_counter += 1;
        // A scope with no `@_` of its own (`sub f() { if 1 { @_ = 7 } }`, the
        // mainline) reads a non-Positional here; restore an empty Array then.
        let args = || Box::new(Expr::ArrayVar("_".to_string()));
        self.compile_expr(&Expr::Ternary {
            cond: Box::new(Expr::Binary {
                left: args(),
                op: crate::token_kind::TokenKind::SmartMatch,
                right: Box::new(Expr::BareWord("Positional".to_string())),
                form: Default::default(),
            }),
            then_expr: args(),
            else_expr: Box::new(Expr::BracketArray(Vec::new(), false)),
        });
        self.code.emit(OpCode::SetLocal(saved));
        saved
    }

    /// `@_ := <top of stack>`: a rebind, so neither the branch's `@_` nor
    /// the restore assigns into (and so mutates) the enclosing `@_` Array.
    fn emit_rebind_args(&mut self) {
        self.code.emit(OpCode::MarkBindContext);
        self.code.emit(OpCode::MarkRebindContext { topic: false });
        self.emit_set_named_var("@_");
    }

    /// The condition value on the stack, copied to a slot when the block of the
    /// `else` takes it as its `@_`. An `elsif` has a condition of its own.
    // Cost: O(n), n = size of the branch's own placeholder scope.
    pub(super) fn keep_condition_for_else(
        &mut self,
        else_branch: &[Stmt],
        is_statement_modifier: bool,
    ) -> Option<u32> {
        if is_statement_modifier
            || matches!(else_branch, [Stmt::If { .. }])
            || !self.block_takes_own_args(else_branch)
        {
            return None;
        }
        let value = self.alloc_fresh_local(&format!("__mutsu_else_arg_{}", self.tmp_counter));
        self.tmp_counter += 1;
        self.code.emit(OpCode::Dup);
        self.code.emit(OpCode::SetLocal(value));
        Some(value)
    }

    /// Bind the `@_` of an `else` block to the condition value kept in `value`.
    // Cost: O(1) to emit.
    pub(super) fn emit_else_args_bind(&mut self, value: u32, cond: &Expr) -> u32 {
        self.code.emit(OpCode::GetLocal(value));
        self.emit_if_args_bind(cond)
    }

    /// Restore the enclosing `@_` saved by [`Compiler::emit_if_args_bind`].
    /// Stack-neutral, so it can follow a value-position branch's result.
    pub(super) fn emit_if_args_restore(&mut self, saved: u32) {
        self.code.emit(OpCode::GetLocal(saved));
        self.emit_rebind_args();
    }

    /// What a routine declared with `return_type` records as its
    /// `CompiledRoutineMetadata::is_definite_return_value`: no `--> spec` is
    /// no definite return, and a spec is classified by
    /// [`Self::is_definite_return_spec`]. The compiler (and the runtime's
    /// forward-declared subs) hand the answer to
    /// `opcode::compiled_routine_metadata`, which sits below the compiler.
    // Cost: O(n), n = the spec's length.
    pub fn definite_return_value(return_type: Option<&String>) -> Option<bool> {
        return_type.map_or(Some(false), |spec| Self::is_definite_return_spec(spec))
    }

    /// Whether `--> spec` names a **definite return value** (a literal or a
    /// lowercase term the sub returns regardless of its body, as in Rakudo's own
    /// `sub refresh($obj --> 1)`) rather than a return *type*. A definite return
    /// makes the body's last expression sink.
    ///
    /// Lowercase alone cannot decide it: Raku's native types are lowercase too,
    /// so `sub f($x --> ulong) { $x }` was read as "return the term `ulong`",
    /// sank the body and answered Nil for every one of `int`/`num`/`str` and the
    /// `NativeCall::Types` C-width aliases. Native type names are therefore
    /// excluded, which is what `is_known_type_constraint` decides.
    ///
    /// A lowercase-named user `subset` (e.g. `subset ipv6_int of UInt where *
    /// < 2**128;`) is likewise excluded via the parser's own
    /// `is_user_declared_type` registry (populated for every `subset`/
    /// `class`/`role`/`grammar`/`enum` declaration during parsing) -- checked
    /// here rather than relying on the interpreter's runtime type registry
    /// because a hoisted sub's signature is validated before an earlier-or-
    /// later `subset` statement has actually *executed* (#8657); parsing,
    /// unlike execution, always completes for the whole file before this
    /// runs, so the registry is already complete regardless of textual order.
    ///
    /// `None` means the parser cannot tell: an imported `constant` may be a
    /// type alias (`my constant word is export = M::T::word`), which only the
    /// runtime twin can see through `is_type_alias_constant` (#11706). Such a
    /// body is compiled to keep its value, and the call's
    /// `finalize_return_with_spec` sinks it when the runtime decides the spec
    /// is a definite return after all. Imports are bound before the module's
    /// subs register, so the runtime answer is reliable there; a LOCAL
    /// constant is not yet initialized when a hoisted sub registers, so it
    /// keeps the parser's answer.
    pub fn is_definite_return_spec(spec: &str) -> Option<bool> {
        let s = spec.trim();
        if s.is_empty() {
            return Some(false);
        }
        if s.starts_with('$')
            || s.starts_with('\"')
            || s.starts_with('\'')
            || s.chars().next().is_some_and(|c| c.is_ascii_digit())
            || (s.starts_with('-') && s[1..].chars().next().is_some_and(|c| c.is_ascii_digit()))
        {
            return Some(true);
        }
        // An uppercase spec naming a known enum VALUE (`--> B` where `enum E
        // <A B C>`) is a definite return of that value, not a type constraint
        // named `B` -- the enum's own TYPE name (`E`) is a separate,
        // parse-time-registered user type and is unaffected (#8022). Checked
        // via the parser's own thread-local enum-value registry
        // (`register_user_enum_value`/`is_user_declared_enum_value`), the only
        // enum-membership fact a static function with no interpreter access
        // can consult; the interpreter's twin check in
        // `Interpreter::is_definite_return_spec` must agree.
        if crate::builtin_enum_consts::is_variant(s)
            || crate::compile_shared::is_qualified_builtin_enum_value(s)
            || super::compile_inputs::is_user_declared_enum_value(s)
        {
            return Some(true);
        }
        // The CORE terms are definite returns whatever types are loaded: a
        // user class `Red::AST::Empty` registers the short name `Empty` too,
        // but `--> Empty` still means the Empty value (#9530). Same order as
        // the runtime twin `Interpreter::is_definite_return_spec`.
        if matches!(
            s,
            "Nil" | "True" | "False" | "Empty" | "pi" | "IterationEnd"
        ) {
            return Some(true);
        }
        if super::compile_inputs::is_user_declared_type(s) {
            return Some(false);
        }
        if matches!(s, "e" | "tau") {
            return Some(true);
        }
        // `--> Enum::Value`: a qualified spelling of a declared enum value is a
        // definite return of that value; the enum's own name is a declared type.
        if let Some((enum_name, value)) = s.rsplit_once("::")
            && super::compile_inputs::is_user_declared_enum_value(value)
            && super::compile_inputs::is_user_declared_type(enum_name)
        {
            return Some(true);
        }
        // A package-qualified name (`static::Types::Fact`, a type imported from
        // a lower-case-named module) is a type, never a value term.
        if s.contains("::")
            && s.chars()
                .all(|c| c.is_ascii_alphanumeric() || c == ':' || c == '_' || c == '-')
        {
            return Some(false);
        }
        // A smiley (`buf8:D`, `int:D`) leaves the name a type.
        let unsmiled = crate::type_smiley::strip_type_smiley(s);
        if s.chars().next().is_some_and(|c| c.is_ascii_lowercase())
            && !crate::known_types::is_known_type_constraint(unsmiled)
        {
            if super::compile_inputs::is_imported_value_term(s) {
                return None;
            }
            return Some(true);
        }
        Some(false)
    }

    pub(super) fn emit_nil_value(&mut self) {
        let nil_idx = self.code.add_constant(Value::NIL);
        self.code.emit(OpCode::LoadConst(nil_idx));
    }

    pub(super) fn compile_stmts_value(&mut self, stmts: &[Stmt]) {
        // Only this list's own tail may return a container (#9060); every other
        // statement, and anything nested in the tail expression, compiles as an
        // ordinary value.
        let rw_branch = std::mem::take(&mut self.rw_tail_branch);
        let saved = self.push_body_scope(stmts);
        if stmts.is_empty() {
            self.emit_nil_value();
            self.pop_dynamic_scope_lexical(saved);
            return;
        }
        // If the block contains CATCH/CONTROL, wrap in implicit try so
        // exceptions are handled (any Raku block can act as a try block).
        if Self::has_catch_or_control(stmts) {
            self.next_try_is_block = true;
            self.rw_tail_branch = rw_branch;
            self.compile_implicit_try(stmts);
            self.pop_dynamic_scope_lexical(saved);
            return;
        }
        // A named `sub` in a value-position branch is visible to the whole
        // branch too (the statement-position twin is in
        // `compile_body_with_implicit_try_inner`).
        self.hoist_sub_decls(stmts, true);
        self.hoist_pending_dynamic_decls(stmts);
        for (i, stmt) in stmts.iter().enumerate() {
            let is_last = i == stmts.len() - 1;
            if is_last {
                let stmt = self.strip_tail_labels(stmt);
                match stmt {
                    // The taken branch's tail of an `is rw` routine's tail `if`
                    // is the routine's lvalue return (ADR-0059, #9060).
                    // A block hands out only what names a container.
                    Stmt::Expr(expr)
                        if rw_branch
                            && (!self.rw_tail_block || self.branch_names_container(expr)) =>
                    {
                        self.compile_return_rw_arg(expr)
                    }
                    Stmt::Assign {
                        op: crate::ast::AssignOp::Assign,
                        ..
                    } if rw_branch => {
                        // A `.map` block's values are taken at once, where
                        // rakudo pulls them one by one: the shared variable
                        // would show its last value in each.
                        self.rw_tail_branch = !self.rw_tail_elems_only;
                        self.compile_tail_stmt_value(stmt);
                    }
                    Stmt::Expr(expr) => {
                        self.with_stmt_root(|c| c.compile_expr(expr));
                        self.keep_block_slice(expr);
                    }
                    Stmt::If {
                        cond,
                        then_branch,
                        else_branch,
                        binding_var,
                        is_statement_modifier,
                        ..
                    } => {
                        // An `elsif` is an `if` nested as the else branch's
                        // tail: it inherits the routine-tail position.
                        self.rw_tail_branch = rw_branch;
                        self.compile_if_value(
                            cond,
                            then_branch,
                            else_branch,
                            binding_var,
                            *is_statement_modifier,
                        );
                        self.rw_tail_branch = false;
                    }
                    // A genuine source `{ ... }` in tail position is a block
                    // literal the enclosing block re-clones on every run, so its
                    // own `state` restarts per execution. That is what
                    // `compile_bare_block_inline` adds over the raw inline
                    // compile (an `OpCode::ResetStateLocals` bracket, plus the
                    // `PushBlockFrame` that makes it an anonymous callframe in a
                    // backtrace); calling the raw one here made the value-
                    // collecting `for` body the one path that kept a nested
                    // block's `state` across iterations, so
                    // `do for ^3 { { state $x = 0; $x++ } }` gave `[0 1 2]`
                    // where raku gives `[0 0 0]`. `compile_block_inline`'s own
                    // tail arm already routes this way — this mirrors it.
                    Stmt::Block(inner) if self.tail_block_wants_argument(inner) => {}
                    Stmt::Block(inner) => {
                        self.rw_tail_branch = rw_branch;
                        if Self::needs_phaser_block_scope(inner) {
                            self.compile_phaser_block_literal_inline(inner);
                        } else {
                            self.compile_bare_block_inline(inner);
                        }
                    }
                    crate::ast::sequence!(_) => self.compile_sequence_value(stmt),
                    s if self.compile_type_decl_value(s) => {}
                    Stmt::VarDecl { .. } => {
                        self.compile_stmt(stmt);
                        // VarDecl returns the variable value (like Raku)
                        let name =
                            crate::term_names::stmt_decl_storage_name(stmt).unwrap_or_default();
                        // ... or, where a container is wanted, the variable.
                        self.rw_tail_branch = rw_branch;
                        self.emit_tail_var_stmt_value(stmt, &name, false);
                    }
                    // A `given`/`when`/`default` in branch-final position must
                    // yield its value (the statement leaves it on the stack —
                    // ADR-0052), just like in a `do {}` block (see
                    // `compile_block_inline`). This keeps `if $c { given $v {
                    // ... } }` and statement-form `with $v { ... }` (lowered to
                    // `if { given }`) value-producing instead of falling through
                    // to Nil, and makes a value-collecting `for` body whose tail
                    // is a when-chain collect the clause's value per iteration
                    // (`do for 1..3 { when 2 { "hit" } }`).
                    s if Self::stmt_nets_a_stack_value(s) => {
                        self.rw_tail_branch = rw_branch && matches!(s, Stmt::Given { .. });
                        self.compile_stmt(stmt);
                        self.rw_tail_branch = false;
                    }
                    // A bare assignment (`$s += $_`, desugared to `Stmt::Assign`)
                    // in value-final position must yield the assigned container,
                    // not Nil. Raku assignment is an expression returning the
                    // lvalue container, so a value-collecting `for` body whose
                    // last statement is `$s += $_` collects the `$s` container
                    // each iteration (`(for 1..3 { $s += $_ })` is `(6, 6, 6)`,
                    // not `(1, 3, 6)`). Route it through `AssignExpr` so it
                    // leaves the same container the parenthesized form
                    // `($s += $_)` would.
                    Stmt::Assign {
                        name,
                        expr,
                        op: op @ (crate::ast::AssignOp::Assign | crate::ast::AssignOp::Bind),
                        target_is_sigilless,
                    } => {
                        self.compile_expr(&Expr::AssignExpr {
                            // A sigil-less target is spelled by its term key
                            // (ADR-12441).
                            name: if *target_is_sigilless {
                                crate::term_names::bareword_target_key(name)
                            } else {
                                name.clone()
                            },
                            expr: Box::new(expr.clone()),
                            is_bind: matches!(op, crate::ast::AssignOp::Bind),
                        });
                    }
                    // A bare call the parser resolved to a *statement* call
                    // (`Stmt::Call`, chosen when the name is a known routine —
                    // e.g. a sub imported by an already-parsed `use`) must still
                    // yield its return value in value-final position. Without
                    // this arm it fell to the sink path below (`SinkPop` + Nil),
                    // so `do for ^2 { imported_sub() }` collected `Nil` per
                    // iteration while the parenthesized form — which parses as
                    // `Stmt::Expr` — collected correctly.
                    Stmt::Call { name, args, .. } => {
                        self.compile_tail_stmt_call_value(*name, args);
                    }
                    // `BEGIN` runs at compile time but is still an ordinary
                    // value-producing statement: in value-final position the
                    // block's value is the phaser body's.
                    Stmt::Phaser {
                        kind: crate::ast::PhaserKind::Begin,
                        body,
                        ..
                    } => {
                        self.compile_check_phaser_value(body);
                    }
                    s if self.compile_tail_builtin_value(s) => {}
                    // A named `sub` is its own value.
                    Stmt::SubDecl { .. } => self.compile_expr_do_stmt(stmt),
                    _ => {
                        self.unsunk_tail = true;
                        self.compile_stmt(stmt);
                        self.emit_nil_value();
                    }
                }
            } else {
                // A non-final statement `given` nets one stack value that would
                // shadow the block's real tail value: it is popped (the final one
                // is the block value and is kept, see the `Stmt::Given` arm above).
                self.compile_stmt_discarding_value(stmt);
            }
        }
        self.pop_dynamic_scope_lexical(saved);
    }

    /// Compile the `if EXPR -> v { }` binding declaration and return the
    /// expression that reads the bound name back (for the truth test and the
    /// branch body). A `\`-prefixed binding names a sigilless pointy
    /// (`if EXPR -> \r { }`): it is registered as a sigilless local BEFORE the
    /// decl compiles, so the store binds the condition value itself instead of
    /// itemizing it into a scalar container (DBIish's `if self._row -> \r
    /// { r.Array }` must not nest the row array), and it reads back as a bare
    /// word rather than a `$`-variable.
    /// The `@`/`%` case additionally returns a declaration the caller must emit
    /// INSIDE the then-branch (see the comment below), so this returns
    /// `(test_expr, deferred_container_decl)`.
    pub(super) fn compile_if_binding_decl(
        &mut self,
        var_name: &str,
        cond: &Expr,
    ) -> (Expr, Option<(String, Expr)>) {
        // `if EXPR -> @a { }` / `-> %h { }` tests EXPR itself, not the bound
        // container. Assigning the condition into an `@`/`%` container changes
        // its truthiness — `my @a = Any` is a one-element `[Any]`, which is
        // true — so a missing hash element (`if %cache{$k} -> @avail { }`, Cro's
        // connection cache) wrongly ran the block and then handed out `Any`.
        // Evaluate the condition once into a hidden scalar and test that; the
        // container itself is only bound once the branch is known to be taken,
        // because binding a non-Positional condition (`if 0 -> @a`) is a type
        // error that must not fire when the branch is not entered.
        // A `&` parameter takes only a Callable, so it is bound there too.
        if var_name.starts_with(['@', '%', '&']) {
            let tmp = format!("__mutsu_tmp_if_cond_{}", self.code.constants.len());
            self.compile_condition_decl(&Self::plain_var_decl(tmp.clone(), cond.clone()));
            return (
                Expr::Var(tmp.clone()),
                Some((var_name.to_string(), Expr::Var(tmp))),
            );
        }
        let is_term = var_name.starts_with('\\');
        let (bare_name, read_expr) = if let Some(bare) = var_name.strip_prefix('\\') {
            self.sigilless_locals.insert(bare.to_string());
            (bare.to_string(), Expr::BareWord(bare.to_string()))
        } else {
            let bare = var_name.trim_start_matches('$').to_string();
            (bare.clone(), Expr::Var(bare))
        };
        // The hidden argument of a pointy `if` whose signature needs the real
        // binder BINDS the condition, so `if $x -> $t is rw { $t = 5 }` writes
        // `$x` (#20932). A copy would hand the binder a fresh container.
        if crate::rakuast::if_branch::is_if_bind_arg_tmp(&bare_name) {
            self.note_hidden_arg(&bare_name, cond);
            let bind_decl = crate::ast::bind_decl::expand(Stmt::VarDecl {
                marks: Default::default(),
                anonymous: false,
                name: bare_name,
                expr: cond.clone(),
                type_constraint: None,
                is_state: false,
                is_our: false,
                is_dynamic: false,
                is_export: false,
                export_tags: vec![],
                custom_traits: Vec::new(),
                has_initializer: false,
                constant: None,
                bind: Some(crate::ast::bind_decl::BindKind::Scalar),
                where_constraint: None,
            });
            self.compile_condition_decl(&bind_decl);
            return (read_expr, None);
        }
        let var_decl = Stmt::VarDecl {
            // A sigilless pointy parameter is a term (ADR-12441).
            marks: crate::ast::var_marks::VarMarks {
                term: if is_term {
                    crate::ast::var_marks::TermMark::Slot
                } else {
                    crate::ast::var_marks::TermMark::No
                },
                // `binding_var` is a trait-less parameter (`is_simple_if_binding`),
                // so a `$` one is readonly (#20922). The hidden condition scalar
                // of any other signature is not the parameter.
                pointy_readonly: !is_term && !crate::rakuast::if_branch::is_if_bind_tmp(&bare_name),
                ..Default::default()
            },
            anonymous: false,
            name: bare_name,
            expr: cond.clone(),
            type_constraint: None,
            is_state: false,
            is_our: false,
            is_dynamic: false,
            is_export: false,
            export_tags: vec![],
            custom_traits: Vec::new(),
            has_initializer: false,
            constant: None,
            bind: None,
            where_constraint: None,
        };
        self.compile_condition_decl(&var_decl);
        (read_expr, None)
    }

    /// Declare the variable that takes a pointy `if`'s condition. The
    /// condition stays the operand of the truth test (`compiler::fatalize`).
    // Cost: O(1) beyond the declaration's own compile.
    fn compile_condition_decl(&mut self, decl: &Stmt) {
        if let Stmt::VarDecl { expr, .. } = decl {
            self.exempt_condition(expr);
        }
        self.compile_stmt(decl);
    }

    /// Emit the deferred `@`/`%` pointy-parameter binding returned by
    /// [`Self::compile_if_binding_decl`]. A pointy parameter BINDS its argument,
    /// so an `Array` condition becomes that array rather than a single-element
    /// copy of it (`if %cache{$k} -> @avail` must see all the elements).
    pub(super) fn compile_if_binding_container_decl(&mut self, decl: &Option<(String, Expr)>) {
        let Some((name, source)) = decl else { return };
        // An `@` parameter binds a Seq through `.cache` (as a routine's `@`
        // parameter does), so `if $s.split(..) -> @parts` sees the List.
        let source = if name.starts_with('@') {
            Expr::Ternary {
                cond: Box::new(Expr::Binary {
                    left: Box::new(source.clone()),
                    op: crate::token_kind::TokenKind::SmartMatch,
                    right: Box::new(Expr::BareWord("Seq".to_string())),
                    form: Default::default(),
                }),
                then_expr: Box::new(Expr::MethodCall {
                    target: Box::new(source.clone()),
                    name: crate::symbol::Symbol::intern("cache"),
                    args: Vec::new(),
                    modifier: None,
                    quoted: false,
                    sugar: false,
                }),
                else_expr: Box::new(source.clone()),
            }
        } else {
            source.clone()
        };
        let mut decl = Self::plain_var_decl(name.clone(), source);
        if let Stmt::VarDecl { marks, .. } = &mut decl {
            marks.pointy_param = true;
        }
        if name.starts_with('&') {
            self.compile_stmt(&decl);
            return;
        }
        self.compile_stmt(&crate::ast::var_marks::with_bound_mark(decl));
    }

    /// A `my NAME = EXPR;` declaration with no traits/constraints.
    pub(super) fn plain_var_decl(name: String, expr: Expr) -> Stmt {
        Stmt::VarDecl {
            marks: Default::default(),
            anonymous: false,
            name,
            expr,
            type_constraint: None,
            is_state: false,
            is_our: false,
            is_dynamic: false,
            is_export: false,
            export_tags: vec![],
            custom_traits: Vec::new(),
            has_initializer: false,
            constant: None,
            bind: None,
            where_constraint: None,
        }
    }

    pub(super) fn compile_if_value_body(
        &mut self,
        cond: &Expr,
        then_branch: &[Stmt],
        else_branch: &[Stmt],
        binding_var: &Option<String>,
        is_statement_modifier: bool,
    ) {
        let own_param = self.if_param_in_branch(binding_var, then_branch, else_branch);
        let (binding_var, then_branch) = match &own_param {
            Some((hidden, branch)) => (hidden, &branch[..]),
            None => (binding_var, then_branch),
        };
        // Taken here so the condition never sees it; handed back to each
        // branch's own value list below (#9060).
        let rw_branch = std::mem::take(&mut self.rw_tail_branch);
        // A statement modifier has no block, so its `@_` is the routine's own.
        let needs_at_underscore =
            !is_statement_modifier && self.branch_takes_own_args(cond, then_branch);
        // A bare `if EXPR { ... $^a ... }` whose block has a scalar placeholder
        // receives the condition value as that placeholder (like `-> $a`), so
        // `if 42 { $^a.say }` prints 42. The bind (and the arity failure when the
        // branch declares more placeholders than the single condition value
        // satisfies) is ADR-0048 D3's shared emitter.
        //
        // An `if`/`unless`/`with`/`without` STATEMENT MODIFIER (including the
        // synthetic `If` `with`/`without` desugar to) has no block of its own,
        // so this binding does not apply: `sub f { $^a if $^n }` must bind
        // `$^a` to the sub's own placeholder argument, not to the modifier's
        // boolean condition result (`$^n.defined`/truthiness).
        let bind_cond_placeholders = binding_var.is_none() && !is_statement_modifier;
        let binds_cond_placeholder =
            bind_cond_placeholders && Self::inlined_body_binds_supplied_value(then_branch);
        let needs_cond_value = needs_at_underscore || binds_cond_placeholder;
        // A topic-binding `if EXPR -> $v { ... }` (or a pointy `elsif`): bind the
        // condition value to `$v` and test the bound variable, mirroring the
        // statement-form desugar (`{ my $v = EXPR; if $v { ... } }`) that
        // `compile_do_if_expr_bound` uses. Without this a value-position pointy
        // `if`/`elsif` fell through to a Nil result (its branch value was lost).
        // A pointy `if EXPR -> $_ { }` binds a FRESH lexical `$_` (like `for -> $_`,
        // not like `my $_ = EXPR`), so its topic must NOT flow back to an enclosing
        // `given $x`'s source variable. `EnterPointyTopic` saves + clears
        // `topic_source_var` for the block; `ExitPointyTopic` (emitted after the if)
        // restores it and the outer `$_`. Only needed when the binding var is the
        // topic `$_` — a named pointy (`-> $v`) declares its own lexical.
        let pointy_topic_scope = binding_var
            .as_deref()
            .is_some_and(|v| v.trim_start_matches('$') == "_");
        if pointy_topic_scope {
            self.code.emit(OpCode::EnterPointyTopic);
        }
        // Its own scope, as in `compile_if_construct`.
        let binding_scope = binding_var
            .as_deref()
            .map(|param| self.open_if_param_scope(param));
        let mut deferred_container_decl = None;
        let mut has_element_source_capture = false;
        if let Some(var_name) = binding_var {
            let (read_expr, deferred) = self.compile_if_binding_decl(var_name, cond);
            deferred_container_decl = deferred;
            self.compile_expr(&read_expr);
        } else {
            has_element_source_capture =
                self.with_element_capture(then_branch, else_branch, cond, |c| c.compile_expr(cond));
        }
        if needs_cond_value {
            // Duplicate condition for @_ / the placeholder (bare if blocks
            // receive the condition value).
            self.code.emit(OpCode::Dup);
        }
        let else_args = self.keep_condition_for_else(else_branch, is_statement_modifier);
        let jump_else = self.code.emit(OpCode::JumpIfFalse(0));
        self.compile_if_binding_container_decl(&deferred_container_decl);
        let mut saved_args = None;
        if needs_at_underscore {
            // Flatten the duplicated condition into the branch's own `@_`.
            saved_args = Some(self.emit_if_args_bind(cond));
        } else if bind_cond_placeholders {
            // Bind the branch's placeholders to the (unflattened) condition value
            // -- ADR-0048 D3.
            self.emit_inlined_body_placeholder_binds(then_branch, ArgSupply::Condition);
        }
        // A branch with ENTER/LEAVE/KEEP/UNDO phasers is a real block scope:
        // its LEAVE must fire when the branch exits, with the branch value
        // still delivered on the stack (OO::Monitors' method wrapper unlocks
        // its monitor lock in a LEAVE inside `if SELF.DEFINITE { ... }`).
        // Value position changes nothing about the branch being a block literal
        // re-cloned per execution — see `OpCode::ResetStateLocals`.
        let then_state_reset = self.emit_branch_state_reset(then_branch, is_statement_modifier);
        self.with_element_tag_pending = has_element_source_capture;
        self.compile_if_value_branch(then_branch, |c| {
            if Self::has_inline_scope_phasers(then_branch) {
                c.compile_phaser_branch(then_branch, PhaserBlockResult::Push);
            } else if is_statement_modifier
                && let [tail] = then_branch
                && Self::is_simple_modifier_stmt(tail)
            {
                // No block, or the one written, so no scope of its own (#23597).
                match tail {
                    Stmt::Expr(expr)
                        if rw_branch && (!c.rw_tail_block || c.branch_names_container(expr)) =>
                    {
                        c.compile_return_rw_arg(expr)
                    }
                    Stmt::Expr(expr) => c.with_stmt_root(|c| c.compile_expr(expr)),
                    _ => {
                        c.rw_tail_branch = rw_branch;
                        c.compile_modifier_stmt_value(tail);
                        c.rw_tail_branch = false;
                    }
                }
            } else {
                c.rw_tail_branch = rw_branch;
                c.next_body_wraps_construct = is_statement_modifier;
                c.compile_stmts_value(then_branch);
            }
        });
        self.with_element_tag_pending = false;
        self.patch_nested_block_state_reset(then_state_reset);
        if let Some(saved) = saved_args {
            self.emit_if_args_restore(saved);
        }
        let jump_end = self.code.emit(OpCode::Jump(0));
        self.code.patch_jump(jump_else);
        // As in `compile_if_construct`: an untaken `with %h<k> { }` drops the
        // tag, which only a topicalizing `else` consumes.
        let else_topicalizes = matches!(else_branch, [Stmt::Given { .. }]);
        if has_element_source_capture && !else_topicalizes {
            self.code.emit(OpCode::ClearElementSource);
        }
        if needs_cond_value {
            // Pop leftover duplicated condition on the false branch.
            self.code.emit(OpCode::Pop);
        }
        if else_branch.is_empty() {
            let empty_idx = self.code.add_constant(Value::slip(vec![]));
            self.code.emit(OpCode::LoadConst(empty_idx));
        } else {
            let saved_args = else_args.map(|value| self.emit_else_args_bind(value, cond));
            let else_state_reset = self.emit_branch_state_reset(else_branch, is_statement_modifier);
            self.with_element_tag_pending = has_element_source_capture && else_topicalizes;
            self.compile_if_value_branch(else_branch, |c| {
                if Self::has_inline_scope_phasers(else_branch) {
                    c.compile_phaser_branch(else_branch, PhaserBlockResult::Push);
                } else {
                    c.rw_tail_branch = rw_branch;
                    c.compile_stmts_value(else_branch);
                }
            });
            self.with_element_tag_pending = false;
            self.patch_nested_block_state_reset(else_state_reset);
            if let Some(saved) = saved_args {
                self.emit_if_args_restore(saved);
            }
        }
        self.code.patch_jump(jump_end);
        if let Some(scope) = binding_scope {
            self.close_if_param_scope(scope);
        }
        if pointy_topic_scope {
            self.code.emit(OpCode::ExitPointyTopic);
        }
    }

    /// Check if a list of statements contains a CATCH or CONTROL block.
    pub(super) fn has_catch_or_control(stmts: &[Stmt]) -> bool {
        stmts
            .iter()
            .any(|s| matches!(s, Stmt::Catch(_) | Stmt::Control(_)))
    }

    /// The env key for the container variable an element subscript targets, used
    /// when topicalizing an element (`given %h<k>` / `given @a[i]`) so the
    /// mutated `$_` can be written back. Returns `%name` for a hash variable,
    /// `@name` for an array variable, and the bare name for a scalar variable
    /// (holding a container). `None` for any other (non-simple-var) target.
    ///
    /// `%?RESOURCES` is excluded even though it parses as a `HashVar`: it is a
    /// synthesized pseudo-hash (`build_resources_for_package`, rebuilt fresh on
    /// every plain read via `GetGlobal`) rather than a real container stored in
    /// locals/env, so the element-source writeback optimization's by-name
    /// locals-store lookup (`TagElementSource`) finds nothing and binds the
    /// topic to Nil — exactly the class of bug the attribute-container filter
    /// above this function's call sites already guards against. Returning
    /// `None` falls through to evaluating the element value directly
    /// (read-only, but correct — `%?RESOURCES` is never assigned to anyway).
    pub(super) fn container_var_name(target: &Expr) -> Option<String> {
        match target {
            Expr::HashVar(name) if name == "?RESOURCES" => None,
            other => other.container_var_key(),
        }
    }

    pub(super) fn body_mutates_topic(stmts: &[Stmt]) -> bool {
        // Only check if the *first* non-SetLine statement assigns `$_` directly.
        // This detects `with`-style topic switches (where the parser inserts a
        // `$_ = <expr>` as the first statement of the then-branch) but avoids
        // falsely triggering on user code like `if COND { ...; $_ = 2 }` where
        // the assignment is NOT at the start. The Block wrapping created when
        // this returns true causes BlockScope to save/restore `$_`, isolating
        // the `with` topic from the outer scope.
        let first_real = stmts.iter().find(|s| !s.is_marker());
        matches!(first_real, Some(Stmt::Assign { name, .. }) if name == "_")
    }

    /// Returns true only if the body contains a `$_ :=` rebind — used by the
    /// `while` loop to decide whether to wrap the body in a `Stmt::Block` so
    /// that the rebind is lexically scoped per iteration, without clobbering
    /// the outer topic. Unlike `body_mutates_topic`, plain `$_ =` (assignment)
    /// does NOT trigger Block wrapping for while loops. Nested blocks are
    /// searched; closures and routines, which bind their own `$_`, are not
    /// (`body_scans::rebinds_topic`).
    // Cost: O(n), n = size of `stmts` outside nested code objects.
    pub(super) fn body_rebinds_topic(stmts: &[Stmt]) -> bool {
        super::body_scans::rebinds_topic(stmts)
    }

    /// Returns true if a branch body declares a block-local `my` variable in
    /// its own scope. Such a declaration shadows an enclosing same-named
    /// binding and, without scoping, would *clobber* it (`my $x=99; if c { my
    /// $x=5 }; say $x` would wrongly print `5`). When true, the
    /// `if`/`unless`/`else` branch is wrapped in a `BlockLocalScope` so the
    /// loop bodies' shadow-only restore re-exposes the outer binding on exit.
    ///
    /// Sees a declaration at statement level, inside an expression (`foo(my
    /// $x = 5)`) and inside `SyntheticBlock` (the parser's inlined wrapper for
    /// destructuring `my ($a, $b) = ...`, which is NOT a separate scope), but
    /// not inside nested blocks, loop bodies, closures or subs, which
    /// introduce their own scopes (`body_scans::declares_block_local`).
    /// `state`/dynamic declarations are excluded: they are not plain
    /// lexical shadows and have their own scoping/restore rules.
    ///
    /// A lexically scoped type (`my class`, `my package`, `my role`) and the
    /// stub package a statically named `require` declares count too: they are
    /// bound in the branch's env like a `my` variable and must not outlive it
    /// (#10594). So is a routine it declares.
    // Cost: O(n), n = size of the part of `stmts` in the branch's own scope.
    pub(super) fn branch_declares_block_local(stmts: &[Stmt]) -> bool {
        super::body_scans::declares_block_local(stmts)
            || Self::branch_declares_routine(stmts)
            // A statically named `require` binds a lexical stub package (see
            // `require_stubs.rs`), which the branch must take away again.
            || !super::require_stubs::static_require_targets(stmts).is_empty()
    }

    /// Whether a branch needs the scope that takes its names back:
    /// [`Self::branch_declares_block_local`], a `use` of it declares the
    /// variables it imports there, or a `state` variable or constant
    /// of it has the name of a variable of this chunk, or of one that a scope
    /// around the chunk may declare. The branch's is bound under the same name,
    /// by which the other may be read.
    // Cost: O(n), n = size of the part of `stmts` in the branch's own scope.
    pub(super) fn branch_takes_names_back(&self, stmts: &[Stmt]) -> bool {
        Self::branch_declares_block_local(stmts)
            || stmts.iter().any(Self::use_declares_variables)
            || super::body_scans::own_lasting_names(stmts)
                .iter()
                .any(|name| {
                    self.local_map.contains_key(*name) || self.enclosing_scope_may_declare(name)
                })
    }

    /// Whether a branch body declares a `sub`/`proto` in its own scope. Such a
    /// branch runs under `BlockLocalScope`, whose exit takes the routine back
    /// out of the registry: a branch's `sub` is lexical to the branch (#21848).
    // Cost: O(n), n = top-level statements.
    pub(super) fn branch_declares_routine(stmts: &[Stmt]) -> bool {
        stmts.iter().any(|s| {
            matches!(s, Stmt::SubDecl { .. } | Stmt::ProtoDecl { .. })
                || super::helpers_ast_utils::is_lexical_rule_decl(s)
        })
    }

    /// Compile an `if`/`unless`/`else` branch body wrapped in a `BlockLocalScope`
    /// opcode (see `branch_declares_block_local`). The opcode runs the body once
    /// under the loop bodies' shadow-only restore, fixing the body-local `my`
    /// clobber without the full env restore of `BlockScope` (which would revert a
    /// `:=` binding the branch makes to an outer variable).
    pub(super) fn compile_block_local_branch(&mut self, stmts: &[Stmt]) {
        let idx = self.code.emit(OpCode::BlockLocalScope {
            body_end: 0,
            succeed_boundary: true,
        });
        // `succeed_boundary: true` already absorbs the succeed at exactly this
        // level, so the body does not need its own `SucceedBarrier`.
        self.in_scope_restored_body(|c| {
            c.with_branch_import_region(stmts, false, |c| {
                c.compile_body_with_implicit_try_inner(stmts, false)
            })
        });
        self.code.patch_block_local_body_end(idx);
    }

    /// Compile an `if`/`unless`/`else` branch whose block-local declarations
    /// coexist with a `let`/`temp` save. The block-local scope remains the
    /// outer scope so its declaration cleanup still runs after the save frame.
    pub(super) fn compile_block_local_branch_with_let(&mut self, stmts: &[Stmt]) {
        let needs_value = Self::has_real_let_deep(stmts);
        let idx = self.code.emit(OpCode::BlockLocalScope {
            body_end: 0,
            succeed_boundary: true,
        });
        self.in_scope_restored_body(|c| {
            let let_idx = c.code.emit(OpCode::LetBlock {
                body_end: 0,
                value_on_stack: needs_value,
            });
            c.with_branch_import_region(stmts, false, |c| {
                if needs_value {
                    c.compile_body_with_implicit_try_value(stmts);
                } else {
                    c.compile_body_with_implicit_try(stmts);
                }
            });
            c.code.patch_let_block_end(let_idx);
            if needs_value {
                // Keep the block-local scope stack-balanced after the frame
                // has inspected the branch's value.
                c.code.emit(OpCode::Pop);
            }
        });
        self.code.patch_block_local_body_end(idx);
    }

    /// Compile the value of an `if` branch: the save frame and the succeed
    /// barrier the branch owns, around `body`, its position-specific lowering.
    pub(super) fn compile_if_value_branch(&mut self, stmts: &[Stmt], body: impl FnOnce(&mut Self)) {
        // The branch is a block, so its imports and its own operators are
        // lexical to it, as in `with_branch_import_region`.
        self.compile_if_value_branch_scoped(stmts, false, |c| {
            c.with_import_scope_region(stmts, body)
        })
    }

    /// As [`Compiler::compile_if_value_branch`], but told whether the branch is
    /// a STATEMENT MODIFIER's body rather than a block. A modifier opens no
    /// `let`/`temp` scope of its own -- see
    /// [`Compiler::compile_if_statement_branch_scoped`], which makes the same
    /// distinction for the statement position -- and is no block for a clause
    /// to end.
    pub(super) fn compile_if_value_branch_scoped(
        &mut self,
        stmts: &[Stmt],
        is_statement_modifier: bool,
        body: impl FnOnce(&mut Self),
    ) {
        if is_statement_modifier {
            body(self);
            return;
        }
        // The code after the `if` can read the variable that a declaration of
        // the branch hides (`{ try { if 1 { my $e = 7 } }; $e }`).
        let scope = self.body_hides_enclosing_variable(stmts).then(|| {
            self.code.emit(OpCode::BlockLocalScope {
                body_end: 0,
                succeed_boundary: false,
            })
        });
        self.with_branch_routine_scope(stmts, |c| {
            c.with_value_let_frame(stmts, |c| {
                c.with_succeed_barrier(stmts, true, body);
                c.emit_block_return_check(crate::ast::block_return::of_branch(stmts));
            })
        });
        if let Some(idx) = scope {
            self.code.patch_block_local_body_end(idx);
        }
    }

    /// Hold the value on the stack, that of a block compiled in line, to the
    /// return type the block declares, if it declares one.
    // Cost: O(l), l = length of the type.
    pub(super) fn emit_block_return_check(&mut self, spec: Option<&str>) {
        if let Some(spec) = spec {
            let spec = self.code.add_constant(Value::str_from(spec));
            self.code.emit(OpCode::CheckBlockReturn(spec));
        }
    }

    /// Open the scope that ends the routines the block `body` declares. A
    /// `while`/`loop`/`repeat` has one for all iterations, as a `for` has
    /// (`ForLoopSpec::body_declares_routines`).
    // Cost: O(n), n = size of the part of `body` in its own scope.
    pub(super) fn open_routine_scope(&mut self, body: &[Stmt]) -> Option<usize> {
        (Self::branch_declares_routine(body)
            || super::body_scans::declares_routine_in_expression(body))
        .then(|| self.code.emit(OpCode::RoutineScope { body_end: 0 }))
    }

    /// Close what [`Self::open_routine_scope`] opened, if it opened one.
    // Cost: O(1).
    pub(super) fn close_routine_scope(&mut self, scope: Option<usize>) {
        if let Some(idx) = scope {
            self.code.patch_routine_scope_end(idx);
        }
    }

    /// Bracket `body`, the code of the block `stmts`, so that a `sub`/`proto`
    /// the block declares ends with it. For a block that is compiled in line
    /// under no scope opcode which takes the routines back itself.
    // Cost: O(n), n = size of the part of `stmts` in its own scope, besides `body`.
    pub(super) fn with_branch_routine_scope(
        &mut self,
        stmts: &[Stmt],
        body: impl FnOnce(&mut Self),
    ) {
        let scope = self.open_routine_scope(stmts);
        body(self);
        self.close_routine_scope(scope);
    }

    /// Bracket `body`, which leaves the value of the block `stmts` on the
    /// stack, with the `let`/`temp` save frame the block owns. The frame reads
    /// the value stack, preserving the enclosing topic.
    pub(super) fn with_value_let_frame(&mut self, stmts: &[Stmt], body: impl FnOnce(&mut Self)) {
        let let_frame = Self::has_let_deep(stmts).then(|| {
            self.code.emit(OpCode::LetBlock {
                body_end: 0,
                value_on_stack: true,
            })
        });
        body(self);
        if let Some(idx) = let_frame {
            self.code.patch_let_block_end(idx);
        }
    }

    /// Compile a loop body (`while`/`until`/C-style `loop`/`repeat`/`for`) as a
    /// scope whose env is restored on exit. The loop opcodes bracket the body
    /// with `push_loop_local_scope`/`pop_loop_local_scope`, which is exactly the
    /// env-restore guarantee `lexically_in_block` stands for, so a `my TYPE $x`
    /// here can use the env-only `SetVarTypeScoped` instead of also writing the
    /// enclosing scope's type metadata.
    ///
    /// `source_body` is the body as written, before `expand_loop_phasers`
    /// lowered it to `stmts`; it decides whether the body's declarations may
    /// skip their per-iteration reset (see `decl_reset.rs`).
    pub(super) fn compile_scope_restored_loop_body(
        &mut self,
        stmts: &[Stmt],
        source_body: &[Stmt],
        is_statement_modifier: bool,
    ) {
        // Read above its declaration, the name of a type of the body means the
        // outer one on every iteration, so each iteration gives it back.
        if !is_statement_modifier && super::body_scans::declares_lexical_type(stmts) {
            let unsunk = self.stmt_unsunk;
            self.stmt_unsunk &= !super::sunk_tail::ends_in_phaser(source_body);
            self.compile_loop_body_block(stmts);
            self.stmt_unsunk = unsunk;
            return;
        }
        let mark = self.loop_body_decl_reset_mark();
        // Each iteration is its own block entry, so a `use` in the body opens
        // (and closes) its import scope once per iteration.
        let saved = std::mem::replace(&mut self.in_real_loop_body, !is_statement_modifier);
        let unsunk = self.stmt_unsunk;
        self.stmt_unsunk &= !super::sunk_tail::ends_in_phaser(source_body);
        self.with_import_scope_region(stmts, |c| {
            c.compile_scope_restored_loop_body_inner(stmts, is_statement_modifier)
        });
        self.stmt_unsunk = unsunk;
        self.in_real_loop_body = saved;
        self.relax_loop_body_decl_resets(mark, source_body, stmts);
    }

    /// Compile a loop body as a block scope of its own, entered once per
    /// iteration, rather than under the restore the loop op does at its end.
    pub(super) fn compile_loop_body_block(&mut self, body: &[Stmt]) {
        self.synthetic_block_body = true;
        self.compile_stmt(&Stmt::Block(body.to_vec()));
    }

    fn compile_scope_restored_loop_body_inner(
        &mut self,
        stmts: &[Stmt],
        is_statement_modifier: bool,
    ) {
        // A statement-modifier loop opens no block in Raku, so a `let`/`temp`
        // in its body resolves at the ENCLOSING block's exit, not per iteration.
        let frame = if is_statement_modifier {
            None
        } else {
            Self::loop_body_let_frame(stmts)
        };
        let Some(needs_value) = frame else {
            self.in_scope_restored_body(|c| {
                // A `for` modifier's body is a block; its frame is parked here,
                // for the block that is written, if there is one.
                if is_statement_modifier
                    && (c.pending_scope_frame.is_none() || Self::is_one_written_block(stmts))
                {
                    c.compile_modifier_body(stmts);
                } else {
                    c.next_body_shares_match_var = is_statement_modifier;
                    c.compile_body_with_implicit_try(stmts);
                    c.next_body_shares_match_var = false;
                }
            });
            return;
        };
        let idx = self.code.emit(OpCode::LetBlock {
            body_end: 0,
            value_on_stack: needs_value,
        });
        if needs_value {
            // A real `let` is rolled back unless the iteration succeeded, so the
            // op needs the iteration's own value — which a sink-context loop
            // body does not otherwise produce. Route it through the value STACK,
            // not the topic the statement-position block uses
            // (`emit_body_let_frame`): a loop body's topic is the loop variable,
            // so writing it would clobber the binding the iteration runs under.
            self.in_scope_restored_body(|c| c.compile_body_with_implicit_try_value(stmts));
        } else {
            // A `temp`-only body always restores, so the op needs no value and
            // the body keeps its ordinary sink lowering. `value_on_stack: false`
            // makes the op read the topic, whose success verdict only `let`
            // entries consult and this body has none.
            self.in_scope_restored_body(|c| c.compile_body_with_implicit_try(stmts));
        }
        self.code.patch_let_block_end(idx);
        if needs_value {
            // The op leaves the value it peeked in place; drop it so the body
            // range stays stack-balanced across iterations.
            self.code.emit(OpCode::Pop);
        }
    }

    /// The `let`/`temp` save frame a loop body owes each of its iterations
    /// (#7677).
    ///
    /// A loop body is a Raku block, so it owns the `let`/`temp` saves its body
    /// records and resolves them at the end of **each iteration** — `temp`
    /// always restores, `let` restores unless the iteration's own value was
    /// defined. The loop opcodes run the body range directly, with no
    /// `OpCode::BlockScope` around it, so the frame has to live *inside* that
    /// range: `OpCode::LetBlock` at its head re-executes, and so re-marks, once
    /// per iteration, which is exactly the per-iteration resolution Raku asks
    /// for.
    ///
    /// `Some(true)` — a real `let` is present and the op needs the iteration's
    /// own value. `Some(false)` — a `temp`-only body, which restores
    /// unconditionally and needs no value. `None`, the overwhelmingly common
    /// case, emits nothing at all, so a loop with no `let`/`temp` in its body
    /// pays nothing for this.
    fn loop_body_let_frame(stmts: &[Stmt]) -> Option<bool> {
        Self::has_let_deep(stmts).then(|| Self::has_real_let_deep(stmts))
    }

    /// [`Self::compile_scope_restored_loop_body`] for a value-collecting loop
    /// body (the `for` expression form), which compiles through
    /// `compile_stmts_value` instead.
    pub(super) fn compile_scope_restored_body_value(
        &mut self,
        stmts: &[Stmt],
        is_statement_modifier: bool,
    ) {
        // The collecting form already leaves the iteration's value on the stack
        // for the loop to gather, so the `let` frame (#7677) needs no lowering
        // change here — only the bracket, reading that same value.
        let let_frame = (!is_statement_modifier)
            .then(|| Self::loop_body_let_frame(stmts))
            .flatten()
            .map(|_| {
                self.code.emit(OpCode::LetBlock {
                    body_end: 0,
                    value_on_stack: true,
                })
            });
        // As in `compile_scope_restored_loop_body`: each iteration gives back
        // the names of the types it declares.
        let type_scope = (!is_statement_modifier
            && super::body_scans::declares_lexical_type(stmts))
        .then(|| {
            self.code.emit(OpCode::BlockLocalScope {
                body_end: 0,
                succeed_boundary: false,
            })
        });
        let saved = std::mem::replace(&mut self.in_real_loop_body, !is_statement_modifier);
        self.with_import_scope_region(stmts, |c| {
            c.in_scope_restored_body(|c| {
                // Same block-start declaration visibility as the statement-position
                // loop body above (`compile_body_with_implicit_try_inner`).
                c.hoist_typed_var_decls(stmts);
                c.hoist_require_stubs(stmts);
                c.compile_stmts_value(stmts);
                c.emit_block_return_check(crate::ast::block_return::declared(stmts));
            })
        });
        self.in_real_loop_body = saved;
        if let Some(idx) = type_scope {
            self.code.patch_block_local_body_end(idx);
        }
        if let Some(idx) = let_frame {
            self.code.patch_let_block_end(idx);
        }
    }

    /// Run `f` with `lexically_in_block` set, restoring the previous value
    /// afterwards. See that field's doc comment for what the flag promises.
    fn in_scope_restored_body(&mut self, f: impl FnOnce(&mut Self)) {
        let saved = std::mem::replace(&mut self.lexically_in_block, true);
        f(self);
        self.lexically_in_block = saved;
    }

    /// Emit the branch a compile-time-constant `if` condition selected, with no
    /// condition evaluation and no jumps around it (ADR-0006 §2.2). Mirrors how
    /// the ordinary `Stmt::If` arm compiles the branch it jumps to, including the
    /// `elsif` chain (which arrives as a lone nested `If` in the else position).
    pub(super) fn compile_resolved_branch(&mut self, stmts: &[Stmt], is_statement_modifier: bool) {
        if stmts.is_empty() {
            return;
        }
        // Folding the condition away does not fold the BLOCK away: the branch is
        // still a block literal the enclosing block re-clones on every run, so
        // its `state` still restarts per execution (`if 1 { state $n; ++$n }`).
        let state_reset = self.emit_branch_state_reset(stmts, is_statement_modifier);
        // A branch's own `my $*x` ends with the branch: run it as a real block,
        // as `compile_if_construct` does for a branch it jumps to (#16199).
        // (A branch that also declares a lexical type keeps the branch scope
        // that takes the type back, which a `do` wrapper does not.)
        let dynamic_block =
            if is_statement_modifier || super::body_scans::declares_lexical_type(stmts) {
                None
            } else {
                super::body_scans::scope_dynamic_branch(stmts, false)
            };
        self.compile_resolved_branch_body(
            dynamic_block.as_deref().unwrap_or(stmts),
            is_statement_modifier,
        );
        self.patch_nested_block_state_reset(state_reset);
    }

    fn compile_resolved_branch_body(&mut self, stmts: &[Stmt], is_statement_modifier: bool) {
        if stmts.len() == 1 && matches!(stmts[0], Stmt::If { .. }) {
            self.compile_stmt(&stmts[0]);
        } else if Self::given_body_needs_phaser_scope(stmts) {
            // Mirrors the ordinary `Stmt::If` arm's own check (`stmt.rs`): a
            // branch with ENTER/LEAVE/KEEP/UNDO phasers is a real block
            // scope whose LEAVE must fire when the branch exits, even though
            // folding away a compile-time-constant condition (`if True {
            // LEAVE ... }`, ADR-0006 §2.2) skips the jump/condition
            // evaluation around it. This doc comment used to just say
            // "mirrors" the ordinary arm without actually doing so for this
            // one case. Deliberately `given_body_needs_phaser_scope`, not
            // `has_block_enter_leave_phasers` — see that function's doc.
            self.compile_phaser_branch(stmts, PhaserBlockResult::Discard);
        } else {
            // A modifier body opens no `let`/`temp` frame of its own.
            self.compile_if_statement_branch_scoped(stmts, is_statement_modifier);
        }
    }

    /// Returns true if any of `stmts`' own top-level statements is a
    /// `when`/`default` clause, or REACHES one through its own expression(s)
    /// without crossing into a nested scope. `do when COND { ... }` is an
    /// ordinary term and can appear at any expression-nesting depth (an
    /// assignment RHS, a call argument, a list element, string
    /// interpolation, ...), and Raku still absorbs the escaping succeed at
    /// THIS block boundary regardless of how deep the `when` is buried
    /// syntactically — a naive scan for the literal `Stmt::When` shape
    /// missed all of those (see `git blame` on this comment for the crash
    /// that motivated the deeper scan; `t/succeed-block-boundary-absorption.t`
    /// pins the fix, `news/2026-08/succeed-absorbing-block-boundary.md`
    /// records the root cause).
    ///
    /// This does NOT descend into a nested block/branch/loop/sub/`given`/
    /// `do {}`/`try` — those either compute their OWN `SucceedBarrier` need
    /// independently when THEY compile, or already absorb a succeed
    /// unconditionally at the VM level regardless of any static scan
    /// (`given`, `do {}`'s `exec_do_block_expr_op`, `try`'s
    /// `exec_try_catch_op_inner`, a loop body's own per-iteration catch, a
    /// sub call's own catch) — a `when` reached through one of those belongs
    /// to that inner boundary, not this one. Trying to see through them here
    /// would only cost an unconditional `OpCode::SucceedBarrier` wrap for
    /// every plain loop/if/block regardless of whether it can ever raise a
    /// succeed, which showed up as extra JIT bailouts for perfectly ordinary
    /// code (`tests/jit_diff.rs`'s `unsupported_opcode_bails_out_cleanly`)
    /// when this was tried unconditionally — so the scan earns its keep by
    /// staying narrow rather than by being skipped. The walk is
    /// `body_scans::reaches_when` (ADR-0137).
    // Cost: O(n), n = size of the part of `stmts` in the block's own scope.
    pub fn body_has_toplevel_when(stmts: &[Stmt]) -> bool {
        super::body_scans::reaches_when(stmts)
    }

    /// ADR-0052: a `given`/`when`/`default` statement nets exactly one value on
    /// the VM stack, on every branch it can take. Every statement-sequence
    /// compiler therefore has to agree about it: pop it when the statement is
    /// not the sequence's value, keep it (and append nothing over it) when it
    /// is. Before ADR-0052 only `Given` did this and the three sequence
    /// compilers disagreed about `When`/`Default`.
    pub(super) fn stmt_nets_a_stack_value(stmt: &Stmt) -> bool {
        matches!(
            stmt,
            // ADR-0052: a `given`/`when`/`default` leaves its clause value.
            Stmt::Given { .. } | Stmt::When { .. } | Stmt::Default(_)
                // `RegisterEnum` pushes the declaration's `Map` -- the value of
                // `enum` in expression position (`my $e = enum Foo <a b c>`).
                // A non-final `enum` statement must therefore be popped like
                // any other net-one-value statement, or the `Map` parks at the
                // frame's stack base and wins over the block's real tail value
                // (`EVAL 'enum E <A B>; my $r = 42; $r'` answered the `Map`).
                // A FINAL one is the block's value, exactly as in rakudo
                // (`EVAL 'enum E <A B>'` is the `Map`).
                | Stmt::EnumDecl { .. }
        )
    }

    /// The goto target a statement label marks (`FOO: ...`).
    // Cost: O(1).
    pub(super) fn emit_label_marker(&mut self, name: &str) {
        let name_idx = self.code.add_constant(Value::str(name.to_string()));
        self.code.emit(OpCode::Label(name_idx));
    }

    /// A block-final `FOO: BAR: stmt`: emit the labels' goto targets and
    /// return `stmt`, which a tail-value compile then treats as the tail --
    /// a labelled statement's value is its statement's (#18283).
    // Cost: O(l), l = labels on the statement.
    pub(super) fn strip_tail_labels<'s>(&mut self, mut stmt: &'s Stmt) -> &'s Stmt {
        while let Stmt::Label { name, stmt: inner } = stmt {
            self.emit_label_marker(name);
            stmt = inner;
        }
        stmt
    }

    /// Classify a `when` matcher by how it was *written*, which is what selects
    /// the falsy value a non-matching clause pushes — see [`WhenMatcherKind`]
    /// for the measured Rakudo table and why the runtime value cannot carry
    /// this on its own.
    pub(super) fn when_matcher_kind(cond: &Expr) -> WhenMatcherKind {
        match cond {
            // A `/.../` literal is a Regex *object* the source still has to
            // build, and Rakudo treats it as computed: `given Any { when /x/ }`
            // is `Bool::False`, unlike `given Any { when 2 }`.
            Expr::Literal(v)
                if !matches!(v.view(), crate::ast::LitView::Regex { adverbs: false }) =>
            {
                WhenMatcherKind::Literal
            }
            Expr::BareWord(_) => WhenMatcherKind::BareName,
            _ => WhenMatcherKind::Computed,
        }
    }

    /// Emit `body` wrapped in a `SucceedBarrier` when it can reach a
    /// `when`/`default` (see [`Self::body_has_toplevel_when`]), otherwise
    /// emit it unchanged. A `when`/`default` succeed unwinds to the nearest
    /// enclosing topicalizer (`given`/`with`) if there is one, otherwise to
    /// the nearest enclosing block-like construct — a bare block, an
    /// `if`/`unless` branch, a loop body, a sub body, or (at the true
    /// mainline) the compilation unit itself. This helper is that boundary
    /// for `if`/`unless` branches and loop bodies; `Stmt::Block`'s own
    /// `SucceedBarrier` (`stmt.rs`) is the twin for a bare `{ ... }`, and
    /// `run()` (`runtime/run.rs`) is the twin for the mainline.
    ///
    /// `has_value`: `body` leaves the block's value on the stack, and so does a
    /// succeed.
    pub(super) fn with_succeed_barrier(
        &mut self,
        stmts: &[Stmt],
        has_value: bool,
        f: impl FnOnce(&mut Self),
    ) {
        if !Self::body_has_toplevel_when(stmts) {
            f(self);
            return;
        }
        let idx = self.code.emit(OpCode::SucceedBarrier {
            body_end: 0,
            has_value,
            reach: Self::succeed_reach(stmts),
        });
        let outer_when = self.enter_barrier_block(stmts);
        f(self);
        self.in_when_block = outer_when;
        self.code.patch_succeed_barrier_body_end(idx);
    }

    /// Note that the body of a block, `stmts`, is compiled next, and answer
    /// what [`Self::in_when_block`] was. A block with a `when` or `default`
    /// block among its statements is what a `succeed` leaves, also one written
    /// outside of the clauses (`given 5 { succeed 3 when Int; when 6 { } }`).
    /// A `when` as a statement modifier does not count (rakudo).
    ///
    /// `takes_signal`: the block's own op takes the signal of a `succeed`, so
    /// one that is for a block further out cannot pass it, and keeps dying
    /// with "succeed without when clause".
    // Cost: O(s), s = statements of the block.
    pub(super) fn enter_when_block(&mut self, stmts: &[Stmt], takes_signal: bool) -> bool {
        let outer = self.in_when_block;
        self.in_when_block &= !takes_signal;
        self.in_when_block |= Self::has_clause(stmts);
        outer
    }

    /// Whether a `when` or `default` block is among `stmts`.
    // Cost: O(s), s = statements.
    fn has_clause(stmts: &[Stmt]) -> bool {
        stmts.iter().any(|stmt| {
            matches!(
                stmt,
                Stmt::Default(_)
                    | Stmt::When {
                        is_statement_modifier: false,
                        ..
                    }
            )
        })
    }

    /// Whether the block of `stmts` has to take a `succeed` that code it runs
    /// raises: it has a clause. Whether any code can raise one is asked when
    /// the barrier runs, since a unit read later may (#25758).
    // Cost: O(s), s = statements.
    pub fn takes_succeed_calls(stmts: &[Stmt]) -> bool {
        Self::has_clause(stmts)
    }

    /// Open the barrier of a body that leaves a value and
    /// [`Self::takes_succeed_calls`]; the caller patches its end.
    // Cost: O(s), s = statements.
    pub(super) fn emit_succeed_taker(&mut self, stmts: &[Stmt]) -> Option<usize> {
        Self::takes_succeed_calls(stmts).then(|| {
            self.code.emit(OpCode::SucceedBarrier {
                body_end: 0,
                has_value: true,
                reach: SucceedReach::CallsOnly,
            })
        })
    }

    /// What the barrier of the block of `stmts` stops.
    // Cost: O(s), s = statements.
    pub(super) fn succeed_reach(stmts: &[Stmt]) -> SucceedReach {
        if Self::takes_succeed_calls(stmts) {
            SucceedReach::Calls
        } else {
            SucceedReach::Clause
        }
    }

    /// [`Self::enter_when_block`] for a block whose own op or barrier takes the
    /// signal. Where that barrier takes a `succeed` of any code, one written in
    /// the block needs no other way to it.
    // Cost: O(s), s = statements.
    pub(super) fn enter_barrier_block(&mut self, stmts: &[Stmt]) -> bool {
        let outer = self.enter_when_block(stmts, true);
        self.in_when_block &= !Self::takes_succeed_calls(stmts);
        outer
    }

    /// Open the barrier of a routine or loop body that
    /// [`Self::takes_succeed_calls`] and whose caller or loop ends it with the
    /// value of a clause; the caller patches its end.
    // Cost: O(s), s = statements.
    pub(super) fn emit_succeed_taker_of_body(&mut self, stmts: &[Stmt]) -> Option<usize> {
        Self::takes_succeed_calls(stmts).then(|| {
            self.in_when_block = false;
            self.code.emit(OpCode::SucceedBarrier {
                body_end: 0,
                has_value: true,
                reach: SucceedReach::CallsOfBody,
            })
        })
    }

    /// End the barrier that `idx` opened, if one was.
    // Cost: O(1).
    pub(super) fn close_succeed_taker(&mut self, idx: Option<usize>) {
        if let Some(idx) = idx {
            self.code.patch_succeed_barrier_body_end(idx);
        }
    }

    /// Whether the signal of [`Self::succeed_of_when_block`] would end in
    /// `stmt` rather than reach the block around it: a loop takes it for the
    /// end of a pass. A `succeed` in a clause has that clause to leave.
    // Cost: O(1).
    pub(super) fn catches_succeed(stmt: &Stmt) -> bool {
        matches!(
            stmt,
            Stmt::For { .. }
                | Stmt::While { .. }
                | Stmt::Loop { .. }
                | Stmt::Default(_)
                | Stmt::When {
                    is_statement_modifier: false,
                    ..
                }
        )
    }

    /// `succeed(ARGS)` in a block that [`Self::enter_when_block`] noted.
    // Cost: O(1).
    pub(super) fn succeed_of_when_block(args: Vec<Expr>) -> Expr {
        Expr::Call {
            name: Symbol::intern("__mutsu_succeed"),
            args,
            listop: true,
        }
    }

    /// Compile a block body, automatically wrapping in implicit try if it contains
    /// CATCH or CONTROL blocks. This should be used for any block context (bare blocks,
    /// if branches, loop bodies, sub bodies) to ensure CATCH/CONTROL are not silently ignored.
    pub(super) fn compile_body_with_implicit_try(&mut self, stmts: &[Stmt]) {
        self.with_succeed_barrier(stmts, false, |c| {
            c.compile_body_with_implicit_try_inner(stmts, false)
        });
    }

    /// Whether `stmt`, the statement of a modifier (`STMT if COND`), needs no
    /// scope beyond the enclosing one and, for a block, its own.
    // Cost: O(1).
    pub(super) fn is_simple_modifier_stmt(stmt: &Stmt) -> bool {
        matches!(
            stmt,
            Stmt::Expr(_)
                | Stmt::Assign { .. }
                | Stmt::Say(_)
                | Stmt::Put(_)
                | Stmt::Print(_)
                | Stmt::Note(_)
                | Stmt::Return(_)
                | Stmt::Die(_)
                | Stmt::Fail(_)
                | Stmt::Take(..)
                | Stmt::Block(_)
        )
    }

    /// Whether a modifier's body is just a block (`{ ... } if COND`).
    // Cost: O(1).
    fn is_one_written_block(stmts: &[Stmt]) -> bool {
        matches!(
            stmts,
            [Stmt::Block(_)] | [Stmt::SetLine(..), Stmt::Block(_)]
        )
    }

    /// The body of a statement modifier (`EXPR if COND`, `EXPR while COND`) in
    /// sink context. A modifier is no block, so a simple statement is compiled
    /// in the enclosing scope and `OUTER::` from it is the enclosing scope's
    /// `OUTER::` (#23597), as [`Self::compile_modifier_body_value`] does.
    // Cost: as compiling the body.
    pub(super) fn compile_modifier_body(&mut self, stmts: &[Stmt]) {
        let simple = !Self::has_catch_or_control(stmts)
            && (Self::is_one_written_block(stmts)
                || stmts.iter().all(|stmt| {
                    !matches!(stmt, Stmt::Block(_))
                        && (matches!(stmt, Stmt::SetLine(..))
                            || Self::is_simple_modifier_stmt(stmt))
                }));
        if !simple {
            self.next_body_wraps_construct = true;
            self.compile_body_with_implicit_try(stmts);
            return;
        }
        let unsunk = self.stmt_unsunk;
        self.with_succeed_barrier(stmts, false, |c| {
            for (i, stmt) in stmts.iter().enumerate() {
                c.compile_stmt_of_dropped_block(stmt, unsunk, i + 1 == stmts.len());
            }
        });
    }

    /// [`Self::compile_body_with_implicit_try`], but leaving the body's own
    /// value on the value stack instead of discarding it.
    ///
    /// Used by the loop-body `let` frame (#7677): `OpCode::LetBlock` judges a
    /// real `let` from the block's own value, and a loop body is compiled in
    /// sink context, so the tail statement has to be compiled for value to
    /// produce one. The caller balances the stack.
    pub(super) fn compile_body_with_implicit_try_value(&mut self, stmts: &[Stmt]) {
        self.with_succeed_barrier(stmts, true, |c| {
            c.compile_body_with_implicit_try_inner(stmts, true)
        });
    }

    fn compile_body_with_implicit_try_inner(&mut self, stmts: &[Stmt], tail_as_value: bool) {
        let unsunk = self.stmt_unsunk;
        let saved = self.push_body_scope(stmts);
        // A block's `my TYPE $x` is in effect for the WHOLE block, so register
        // the constraints at entry (see `hoist_typed_var_decls`). This is the
        // shared entry point for if/else branches and loop bodies; the
        // CATCH/CONTROL arm below re-enters through `compile_block_inline`,
        // which hoists on its own, so hoist only in the plain arm.
        if Self::has_catch_or_control(stmts) {
            self.next_try_is_block = true;
            // The implicit-try region leaves the body's value on the stack; a
            // caller that asked for that value keeps it, and otherwise the
            // tail is sunk inside the region and its `Nil` popped.
            if tail_as_value {
                self.compile_implicit_try(stmts);
            } else if unsunk {
                self.compile_implicit_try(stmts);
                self.code.emit(OpCode::Pop);
            } else {
                self.compile_implicit_try_sunk(stmts);
                self.code.emit(OpCode::Pop);
            }
        } else {
            self.hoist_typed_var_decls(stmts);
            self.hoist_require_stubs(stmts);
            // A named `sub` declared in an `if`/`else` branch is visible to the
            // whole branch (Linux::Fuser calls `do_tests(...)` above its
            // `sub do_tests` inside `if $*KERNEL.name eq 'linux' { ... }`).
            self.hoist_sub_decls(stmts, true);
            let last = stmts.len().wrapping_sub(1);
            let written_last = super::sunk_tail::written_last(stmts);
            for (i, s) in stmts.iter().enumerate() {
                if tail_as_value && i == last {
                    self.compile_last_stmt_as_value(s);
                    continue;
                }
                // A statement `given` always nets one stack value (see
                // `exec_given_op`). This body is statement position — its value
                // is never read — so it is popped, or a `with $p { ... }` (lowered
                // to `if .defined { given ... }`) leaks its block value past the
                // `if`, shadowing the enclosing block's real tail value on the
                // `eval_block_value` (stack.last()) call path.
                if tail_as_value {
                    self.compile_stmt_discarding_value(s);
                } else {
                    self.compile_stmt_of_dropped_block(s, unsunk, Some(i) == written_last);
                }
            }
            if tail_as_value && stmts.is_empty() {
                // An empty body still owes the frame a value to judge.
                self.code.emit(OpCode::LoadTrue);
            }
        }
        self.pop_dynamic_scope_lexical(saved);
    }

    /// Compile a genuine `try` block/expression (Expr::Try { body, catch }) to a
    /// TryCatch opcode. This region *traps*: an exception that no handler
    /// matched is swallowed into `$!`.
    pub(super) fn compile_try(&mut self, body: &[Stmt], catch: &Option<Vec<Stmt>>) {
        let assigned = self.declare_ahead_of_try(body);
        let body = assigned.as_deref().unwrap_or(body);
        // The source block belonging to `try { ... }` is a genuine anonymous
        // Raku callframe, just like a standalone bare block.  The TryCatch
        // boundary carries that fact to the VM so a backtrace captured in the
        // body includes it.
        // It is cloned at each entry; `try EXPR` has no block to clone.
        let state_reset = (!super::require_stubs::is_prefix_try_body(body))
            .then(|| self.emit_nested_block_state_reset(body))
            .flatten();
        self.next_try_is_bare_block = true;
        self.with_try_fatalize(body, |c| {
            c.compile_try_region(body, catch, true, false, false)
        });
        self.patch_nested_block_state_reset(state_reset);
    }

    /// Compile the exception-catching form used by `nqp::handle`, whose
    /// handler expression is itself the value of the form. Ordinary `try`
    /// and phaser regions intentionally discard their catch value.
    pub(super) fn compile_try_with_catch_value(
        &mut self,
        body: &[Stmt],
        catch: &Option<Vec<Stmt>>,
    ) {
        self.next_try_is_bare_block = true;
        self.compile_try_region(body, catch, true, true, false);
    }

    /// Compile the implicit TryCatch wrapper the compiler puts around any block
    /// or routine body that merely *contains* a `CATCH`/`CONTROL` phaser. The
    /// phaser needs a region to observe, but the region is not a `try`, so an
    /// exception no handler matched propagates out of it instead of being
    /// swallowed (`{ die "x"; CONTROL { } }` dies).
    pub(super) fn compile_implicit_try(&mut self, body: &[Stmt]) {
        self.compile_try_region(body, &None, false, false, false);
    }

    /// [`Self::compile_implicit_try`] for a body whose value nobody takes (a
    /// loop body or a branch in sink context): the tail statement is compiled
    /// as an ordinary statement, so it is sunk as it would be without the
    /// `CATCH`/`CONTROL` (a lazy `.map` there runs, #20450), and the region
    /// leaves `Nil`.
    pub(super) fn compile_implicit_try_sunk(&mut self, body: &[Stmt]) {
        self.compile_try_region(body, &None, false, false, true);
    }

    pub(super) fn compile_try_region(
        &mut self,
        body: &[Stmt],
        catch: &Option<Vec<Stmt>>,
        traps: bool,
        catch_value: bool,
        sink_tail: bool,
    ) {
        // The region is a `:=` source (`$x := try { $s }`): its tail hands out
        // its container.
        let rw_branch = std::mem::take(&mut self.rw_tail_branch) && !sink_tail;
        // A body that also has ENTER/LEAVE-family phasers is a phaser scope
        // with this region inside it (`helpers_phaser_try`).
        // Only a region with an explicit handler: rakudo's CATCH/CONTROL
        // covers the block's body, not its phasers, while a handler-less
        // `try` also traps a `die` in its ENTER/LEAVE (S04-phasers).
        let has_handler = catch.is_some()
            || body
                .iter()
                .any(|s| matches!(s, Stmt::Catch(_) | Stmt::Control(_)));
        let inlined = self.next_try_is_block || traps;
        let is_try_block = traps && !super::require_stubs::is_prefix_try_body(body);
        if has_handler && Self::try_region_needs_inner_phaser_scope(body, inlined) {
            self.next_try_is_block = false;
            self.next_phaser_scope_hoists = inlined;
            let region = super::helpers_phaser_try::PhaserTryRegion {
                catch: catch.clone(),
                traps,
                catch_value,
                sink_tail,
                decay_failure: std::mem::take(&mut self.next_try_decays_failure),
                is_bare_block: std::mem::take(&mut self.next_try_is_bare_block),
            };
            if !traps {
                self.mark_scope_no_block();
            }
            let mut saved_scope = self.push_dynamic_scope_lexical();
            if is_try_block {
                self.open_own_match_var(&mut saved_scope, body);
            }
            // The region inside opens the scope of the body.
            self.mark_scope_no_block();
            self.rw_tail_branch = rw_branch;
            self.compile_phaser_block_scope_inner(body, PhaserBlockResult::Push, Some(region));
            self.pop_dynamic_scope_lexical(saved_scope);
            return;
        }
        let decays = std::mem::take(&mut self.next_try_decays_failure);
        let failure_value = if !traps || Self::own_fatal_pragma(body) == Some(false) {
            crate::opcode::FailureValue::Kept
        } else if decays {
            crate::opcode::FailureValue::Decays
        } else {
            crate::opcode::FailureValue::Caught
        };
        // Without `try`, the region is the body of the block just entered.
        if !traps {
            self.mark_scope_no_block();
        }
        let hands_over_scope = std::mem::take(&mut self.next_try_hands_over_scope);
        // `try my $x = 9` is a statement of the scope around it, so what it
        // declares is that scope's (#25663).
        let mut saved = (!traps || is_try_block).then(|| self.push_dynamic_scope_lexical());
        if is_try_block && let Some(saved) = &mut saved {
            self.open_own_match_var(saved, body);
        }
        // Detect duplicate CATCH/CONTROL phasers in the same block: Raku
        // requires at most one of each per block (X::Phaser::Multiple).
        let catch_count = body.iter().filter(|s| matches!(s, Stmt::Catch(_))).count();
        let control_count = body
            .iter()
            .filter(|s| matches!(s, Stmt::Control(_)))
            .count();
        if catch_count > 1 || control_count > 1 {
            let kind = if catch_count > 1 { "CATCH" } else { "CONTROL" };
            let msg = format!("Only one {} block is allowed", kind);
            let mut attrs = std::collections::HashMap::new();
            attrs.insert("message".to_string(), Value::str(msg));
            attrs.insert("block".to_string(), Value::str(kind.to_string()));
            let exc =
                Value::make_instance(crate::symbol::Symbol::intern("X::Phaser::Multiple"), attrs);
            let idx = self.code.add_constant(exc);
            self.code.emit(OpCode::LoadConst(idx));
            self.code.emit(OpCode::Die {
                user_throw: false,
                list_arg: false,
            });
            if let Some(saved) = saved {
                self.pop_dynamic_scope_lexical(saved);
            }
            return;
        }
        // Separate CATCH/CONTROL blocks from body. Also track, in the
        // ORIGINAL textual order, whether a CATCH/CONTROL phaser is the last
        // thing in the block (nothing but `SetLine` markers following it) --
        // see `discards_tail_value` below, which uses this to decide whether
        // the block's would-be-tail statement is sunk.
        let mut main_stmts = Vec::new();
        let mut catch_stmts = catch.clone();
        let mut control_stmts: Option<Vec<Stmt>> = None;
        let mut phaser_is_last_in_body = false;
        for stmt in body {
            if let Stmt::Catch(catch_body) = stmt {
                catch_stmts = Some(catch_body.clone());
                phaser_is_last_in_body = true;
            } else if let Stmt::Control(control_body) = stmt {
                control_stmts = Some(control_body.clone());
                phaser_is_last_in_body = true;
            } else {
                main_stmts.push(stmt.clone());
                if !matches!(stmt, Stmt::SetLine(..)) {
                    phaser_is_last_in_body = false;
                }
            }
        }
        // ADR-0048 Phase 2: a standalone `CATCH {}`/`CONTROL {}` phaser body
        // does not take a signature in raku. Checked here (after extraction
        // from `body`, for both a genuine `try {}` and any other block that
        // merely contains one of these phasers) rather than at the
        // `Stmt::Catch`/`Stmt::Control` catch-all no-op arm in
        // `compile_stmt`, since that arm is only reached for an orphan
        // phaser this extraction never sees.
        if let Some(ref catch_body) = catch_stmts
            && self.emit_block_placeholder_die(catch_body)
        {
            if let Some(saved) = saved {
                self.pop_dynamic_scope_lexical(saved);
            }
            return;
        }
        if let Some(ref control_body) = control_stmts
            && self.emit_block_placeholder_die(control_body)
        {
            if let Some(saved) = saved {
                self.pop_dynamic_scope_lexical(saved);
            }
            return;
        }
        let has_explicit_catch = catch_stmts.is_some();
        let resume_safe = control_stmts
            .as_deref()
            .map(Self::control_block_is_resume_safe)
            .unwrap_or(false);
        let control_offers = control_stmts
            .as_deref()
            .map(|body| crate::opcode::ControlOffers {
                take: Self::control_block_offer(body, "CX::Take"),
                emit: Self::control_block_offer(body, "CX::Emit"),
            })
            .unwrap_or_default();
        // `nqp::handle` compiles its handler expression itself.
        if !catch_value {
            catch_stmts = catch_stmts.map(super::helpers_phaser_try::guarded_handler);
        }
        control_stmts = control_stmts.map(super::helpers_phaser_try::guarded_handler);
        // Emit TryCatch placeholder. Mark it a bare-block callframe when the
        // `Stmt::Block` arm requested it for a genuine source
        // `{ ...; CATCH { } }`, or for the source block of an explicit `try`.
        let is_bare_block = std::mem::take(&mut self.next_try_is_bare_block);
        // A braced `try { ... }`, or a block with a CATCH/CONTROL, is a scope,
        // but it only owns the lexical type names and routines it binds if
        // something takes them away on exit: the stub package of a `require`
        // (declared at the head of the body, as a branch's would be), a `my
        // class`/`my package`/`my role` (#10594) and a `sub`, which the whole
        // body and its handlers see. Of the `my` variables only one bound to a
        // value (`my $x := 3`) needs the scope: it is readonly by name, for
        // whatever reads that name.
        let is_block = std::mem::take(&mut self.next_try_is_block) || traps;
        // A `my $*x` is found by name, by whatever the program calls next.
        // So does one that hides an enclosing variable: a loop around the
        // block would take it for a declaration of its own body (#23440).
        // The phaser scope around a region that hands its scope over does this.
        // A statement-prefix `try STMT` opens no scope.
        let own_scope = (is_block
            && !hands_over_scope
            && !super::require_stubs::is_prefix_try_body(body)
            && (super::body_scans::marks_readonly(body)
                || super::body_scans::declares_dynamic_local(body)
                || Self::try_body_binds_lexical_types(body)
                || self.body_hides_enclosing_variable(body)))
        .then(|| {
            let idx = self.code.emit(OpCode::BlockLocalScope {
                body_end: 0,
                succeed_boundary: false,
            });
            self.hoist_sub_decls(&main_stmts, true);
            idx
        });
        let try_idx = self.code.emit(OpCode::TryCatch {
            catch_start: 0,
            control_start: 0,
            body_end: 0,
            visible_locals: Arc::from([]),
            reflective_control: false,
            reflective_catch: false,
            explicit_catch: has_explicit_catch,
            catch_value,
            resume_safe,
            control_offers,
            is_bare_block,
            traps,
            failure_value,
        });
        // Compile main body (last Stmt::Expr/Call leaves value on stack)
        let mut main_leaves_value = false;
        // A braced `try { ... }` (`traps`) is an inlined block like a bare
        // one, so a `FIRST` in it runs on every entry from a phaser scope
        // (#17992). An implicit try region is a callable body or a block's
        // CATCH region, whose `FIRST` is handled by that body.
        let inline_scope_phasers = if traps {
            Self::has_inline_scope_phasers(&main_stmts)
        } else {
            Self::has_block_enter_leave_phasers(&main_stmts)
        };
        if inline_scope_phasers {
            // The body is a real phaser block scope whose trailing value stays
            // on the stack. Routing it through the statement-position block
            // discarded the value and read the enclosing `$_` instead, so a
            // routine with `CATCH` plus `LEAVE`/`KEEP` returned `Any`
            // (Red's `automatic-transaction`).
            self.mark_scope_no_block();
            let saved_scope = self.push_dynamic_scope_lexical();
            self.rw_tail_branch = rw_branch;
            self.compile_phaser_block_scope(&main_stmts, PhaserBlockResult::Push);
            self.pop_dynamic_scope_lexical(saved_scope);
            main_leaves_value = true;
        } else {
            // A CATCH/CONTROL phaser occupies a slot in the block's statement
            // sequence for tail-position purposes, exactly like an ordinary
            // statement, even though it does not run in textual order (it only
            // fires on an exception/control signal). So the would-be-tail
            // statement is sunk in place (Raku: "Useless use of ... in sink
            // context") ONLY when the phaser is textually the LAST thing in
            // the block -- i.e. it "follows" that statement, bumping it out of
            // tail position. When the phaser comes BEFORE the real last
            // statement, that statement is still the tail and its value still
            // flows through normally. Verified against `raku`:
            //   sub f { 42; CATCH { default { } } }; say f();   # Nil (phaser after)
            //   sub f { CATCH { default { } }; 42 }; say f();   # 42  (phaser before)
            // So the sink applies only when `phaser_is_last_in_body` is true.
            let discards_tail_value = phaser_is_last_in_body || sink_tail;
            self.hoist_pending_dynamic_decls(&main_stmts);
            let handlers: Vec<&[Stmt]> = [catch_stmts.as_deref(), control_stmts.as_deref()]
                .into_iter()
                .flatten()
                .collect();
            self.predeclare_handler_visible(&main_stmts, &handlers);
            for (i, stmt) in main_stmts.iter().enumerate() {
                let is_last = i == main_stmts.len() - 1 && !discards_tail_value;
                // Keep the final expression's value on the stack so the try
                // block evaluates to it (the value of a `do`/sub/closure body).
                // compile_try always leaves exactly one value (LoadNil below
                // when none), so stack discipline is unchanged for
                // statement-context callers.
                if is_last {
                    let stmt = self.strip_tail_labels(stmt);
                    if let Stmt::Expr(expr) = stmt
                        && rw_branch
                        && self.names_tail_container(expr)
                    {
                        self.compile_tail_container(expr);
                        main_leaves_value = true;
                        continue;
                    }
                    if let Stmt::Expr(expr) = stmt {
                        // The tail of an `is rw` routine body wrapped in an
                        // implicit try (a body with CATCH/CONTROL) is still the
                        // routine's lvalue return (ADR-0059 Slice 2).
                        self.compile_routine_tail_expr(expr);
                        main_leaves_value = true;
                        continue;
                    } else if let Stmt::Call { name, args, .. } = stmt {
                        self.compile_tail_stmt_call_value(*name, args);
                        main_leaves_value = true;
                        continue;
                    }
                    // `try { say $x }` is the `True` of the `say`.
                    if self.compile_tail_builtin_value(stmt) {
                        main_leaves_value = true;
                        continue;
                    }
                    // A statement modifier is represented as `Stmt::If`, even
                    // when it is the final expression in a try block (`try {
                    // value if condition }`). Compile that tail in value
                    // position so the conditional result reaches the try's
                    // result stack instead of falling through to Nil.
                    if matches!(stmt, Stmt::If { .. }) {
                        self.rw_tail_branch = rw_branch;
                        self.compile_tail_stmt_value(stmt);
                        main_leaves_value = true;
                        continue;
                    }
                    // A tail assignment yields the assigned value, as it does
                    // in a `do` block (`try { $x = 9 }` is 9, #11188), and a
                    // tail declaration the variable, or the list of them.
                    if matches!(
                        stmt,
                        Stmt::Assign { .. }
                            | Stmt::Take(_, crate::ast::TakeKind::Take | crate::ast::TakeKind::Rw)
                            | Stmt::VarDecl { .. }
                            | Stmt::SubDecl { .. }
                            | Stmt::ClassDecl { .. }
                            | Stmt::RoleDecl { .. }
                            | Stmt::SubsetDecl { .. }
                            | Stmt::Package { .. }
                            | crate::ast::sequence!(_)
                    ) {
                        self.rw_tail_branch = rw_branch;
                        self.compile_tail_stmt_value(stmt);
                        main_leaves_value = true;
                        continue;
                    }
                    // A tail bare `{ ... }` yields its own tail value, as it
                    // does in a body without a CATCH: `sub f { CATCH {...};
                    // { 42 } }` is 42, not Nil (Red's grouped `.map`, whose
                    // CATCH precedes a block holding the projection).
                    if let Stmt::Block(block_body) = stmt {
                        // Invoked with no arguments, so a placeholder fails
                        // its arity check (ADR-0048 D3/D6) and leaves no value.
                        if self.emit_inlined_body_placeholder_binds(block_body, ArgSupply::None) {
                            continue;
                        }
                        // Its own phasers run around it (inlining drops them).
                        if Self::needs_phaser_block_scope(block_body) {
                            let saved_scope = self.push_dynamic_scope_lexical();
                            self.compile_unhoisted_phaser_block(
                                block_body,
                                PhaserBlockResult::Push,
                            );
                            self.pop_dynamic_scope_lexical(saved_scope);
                        } else {
                            // A real block, as `do { ... }` compiles one: what
                            // a `use` in it imports is dropped on every exit,
                            // a `die` included.
                            self.compile_do_block_expr(
                                block_body,
                                &None,
                                crate::ast::DoBlockOrigin::SourceBlock,
                            );
                        }
                        main_leaves_value = true;
                        continue;
                    }
                    // A tail `given`/`when`/`default` leaves its value on the
                    // stack (ADR-0052) and IS the region's value.
                    if Self::stmt_nets_a_stack_value(stmt) {
                        self.compile_stmt(stmt);
                        main_leaves_value = true;
                        continue;
                    }
                }
                // A loop that ends the block does not sink what its body answers.
                self.unsunk_tail = is_last;
                // A non-tail one must be popped, or it shadows the real tail.
                self.compile_stmt_discarding_value(stmt);
            }
        }
        if !main_leaves_value {
            self.code.emit(OpCode::LoadNil);
        }
        // A `try` throws a trailing unhandled Failure *value* into its handler
        // (`try { CATCH {...}; Failure.new }` runs the CATCH) —
        // `ThrowIfFailure` peeks and keeps the value so a normal trailing
        // value is still the result. A routine or block that merely holds a
        // CATCH returns its tail Failure as a value
        // (`sub { CATCH {...}; Failure.new }` is that Failure; Red's
        // `automatic-transaction` returns one). A tail the CATCH follows is
        // sunk in place above, which throws it. A bare variable tail counts
        // too: rakudo's `try { $f }` throws an unhandled `$f` (#19910).
        if failure_value != crate::opcode::FailureValue::Kept {
            self.code.emit(OpCode::ThrowIfFailure);
        }
        // The handler is compiled after the protected body, but executes in
        // this scope. The active scope frames identify visible declarations;
        // local_map also retains names from closed nested blocks.
        if control_stmts.is_some() || catch_stmts.is_some() {
            let mut names = std::collections::HashMap::new();
            for (name, &slot) in &self.local_map {
                if !crate::env::is_plain_user_lexical(name)
                    || !self
                        .local_scopes
                        .iter()
                        .any(|scope| scope.contains_key(name))
                {
                    continue;
                }
                names.insert(crate::symbol::Symbol::intern(name), Some(slot));
                if !name.starts_with(['$', '@', '%', '&']) {
                    names.insert(
                        crate::symbol::Symbol::intern(&format!("${name}")),
                        Some(slot),
                    );
                }
            }
            // The monotonic local table also contains names declared in a
            // nested body that has since closed. Mask both spellings so a
            // reflective lookup cannot reach that body's binding through a
            // caller or static link when the CONTROL handler runs.
            for name in &self.code.locals {
                if !crate::env::is_plain_user_lexical(name) {
                    continue;
                }
                names
                    .entry(crate::symbol::Symbol::intern(name))
                    .or_insert(None);
                if !name.starts_with(['$', '@', '%', '&']) {
                    names
                        .entry(crate::symbol::Symbol::intern(&format!("${name}")))
                        .or_insert(None);
                }
            }
            let mut visible: Vec<_> = names.into_iter().collect();
            visible.sort_by(|a, b| a.0.as_str().cmp(b.0.as_str()));
            if let OpCode::TryCatch { visible_locals, .. } = &mut self.code.ops[try_idx] {
                *visible_locals = Arc::from(visible);
            }
        }
        // Jump over catch/control on success.
        let jump_end = self.code.emit(OpCode::Jump(0));
        // Patch catch_start.
        self.code.patch_try_catch_start(try_idx);
        // Compile catch block.
        let mut jump_after_catch = None;
        if let Some(ref catch_body) = catch_stmts {
            // If the catch body itself contains a nested CATCH/CONTROL,
            // wrap it in an implicit try so exceptions thrown inside the
            // outer CATCH can be handled by the nested CATCH.
            if Self::has_catch_or_control(catch_body) {
                self.compile_implicit_try(catch_body);
                if !catch_value {
                    self.code.emit(OpCode::Pop);
                }
            } else {
                for stmt in catch_body {
                    if catch_value {
                        self.compile_stmt(stmt);
                    } else {
                        self.compile_stmt_of_sunk_block(stmt);
                    }
                }
            }
            if control_stmts.is_some() {
                jump_after_catch = Some(self.code.emit(OpCode::Jump(0)));
            }
        }
        // Ordinary catch/phaser regions discard their value. `nqp::handle`
        // preserves the handler expression's result instead.
        if !catch_value {
            self.code.emit(OpCode::LoadNil);
        }
        // Patch control_start.
        self.code.patch_try_control_start(try_idx);
        // Compile control block.
        if let Some(ref control_body) = control_stmts {
            for stmt in control_body {
                self.compile_stmt_of_sunk_block(stmt);
            }
            // control result is Nil
            self.code.emit(OpCode::LoadNil);
        }
        // Patch body_end and jump targets.
        self.code.patch_try_body_end(try_idx);
        if catch_stmts.is_some() {
            let (start, end) = match &self.code.ops[try_idx] {
                OpCode::TryCatch {
                    catch_start,
                    control_start,
                    ..
                } => (*catch_start as usize, *control_start as usize),
                _ => unreachable!("try placeholder must remain a TryCatch"),
            };
            let reflective = self.code.handler_reads_names_reflectively(start, end);
            if let OpCode::TryCatch {
                reflective_catch, ..
            } = &mut self.code.ops[try_idx]
            {
                *reflective_catch = reflective;
            }
        }
        if control_stmts.is_some() {
            let (start, end) = match &self.code.ops[try_idx] {
                OpCode::TryCatch {
                    control_start,
                    body_end,
                    ..
                } => (*control_start as usize, *body_end as usize),
                _ => unreachable!("try placeholder must remain a TryCatch"),
            };
            let reflective = self.code.handler_reads_names_reflectively(start, end);
            if let OpCode::TryCatch {
                reflective_control, ..
            } = &mut self.code.ops[try_idx]
            {
                *reflective_control = reflective;
            }
        }
        self.code.patch_jump(jump_end);
        if let Some(j) = jump_after_catch {
            self.code.patch_jump(j);
        }
        if let Some(idx) = own_scope {
            self.code.patch_block_local_body_end(idx);
        }
        if hands_over_scope {
            self.open_region_scope = saved;
        } else {
            if let Some(saved) = saved {
                self.pop_dynamic_scope_lexical(saved);
            }
        }
    }

    /// Compile a tail-position statement call (`Stmt::Call` as the last
    /// statement of a body) so its value stays on the stack -- the body's
    /// result. It is exactly the expression form's call (`CallFunc` /
    /// `CallFuncNamed`), whose value is the real return value. (A tail call
    /// with named args once fell to a value-less statement op and the routine
    /// returned its topic instead: JSON::Marshal's `to-json($ret,
    /// :$sorted-keys, :$pretty)` tail made `marshal` return Any.)
    /// Compile a statement-form builtin (`say`, `put`, `print`, `note`, `take`,
    /// `take-rw`) that ends a block, leaving its value on the stack: the
    /// output routines answer `True`, `take` the value it took. `false` (and
    /// nothing compiled) for any other statement.
    // Cost: as compiling the statement.
    pub(super) fn compile_tail_builtin_value(&mut self, stmt: &Stmt) -> bool {
        match stmt {
            Stmt::Say(_) | Stmt::Put(_) | Stmt::Print(_) | Stmt::Note(_) => {
                self.compile_stmt(stmt);
                self.code.emit(OpCode::LoadOutputResult);
            }
            Stmt::Take(expr, kind) => self.compile_take(expr, *kind, true),
            _ => return false,
        }
        true
    }

    pub(super) fn compile_tail_stmt_call_value(
        &mut self,
        name: crate::symbol::Symbol,
        args: &[CallArg],
    ) {
        // An invocant colon makes this a method call on the first argument
        // (`warn $x:` is `$x.warn`), exactly as the statement-position
        // `Stmt::Call` arm already handles. Without this the `CallArg::Invocant`
        // reached the named/slip branch below and hit its `unreachable!()`
        // (#8141).
        if let Some(method_call) = Self::invocant_colon_method_call(name, args) {
            self.compile_expr(&method_call);
            return;
        }
        let rewritten_args = Self::rewrite_stmt_call_args(name.as_str(), args);
        self.compile_expr(&Expr::Call {
            name: self.fatal_call_name(name),
            args: Self::call_args_to_expr_args(&rewritten_args),
            listop: false,
        });
    }

    /// Classify a CONTROL block as "resume-safe": it always `.resume`s and
    /// never `succeed`s/`when`-exits, so a `warn` caught by it can be handled
    /// *inline* at the deep raise site (see `Interpreter::builtin_warn`) without
    /// unwinding the Rust call stack — the mechanism behind cross-frame
    /// resumable warns. Conservative: anything it does not recognise → false
    /// (falls back to the existing unwinding path).
    // ast-walkers: allow -- classifies the arms of one CONTROL block; any other shape is unsafe
    fn control_block_is_resume_safe(stmts: &[Stmt]) -> bool {
        let meaningful: Vec<&Stmt> = stmts.iter().filter(|s| !s.is_marker()).collect();
        if meaningful.is_empty() {
            return false;
        }
        // A single `default { ... }` delegates to its body — the common
        // `CONTROL { default { ...; .resume } }` shape.
        if meaningful.len() == 1
            && let Stmt::Default(body) = meaningful[0]
        {
            return Self::control_block_is_resume_safe(body);
        }
        // All-arms form: `CONTROL { when CX::Warn { ...; .resume } ... }`. Only
        // warns are routed through the inline mechanism, so what matters is the
        // arm a CX::Warn lands in: the FIRST explicit `when CX::Warn` or
        // `default` arm. `when` is first-match (a matching arm `succeed`s out of
        // the block), so every arm after that one is unreachable for a warn --
        // `when CX::Warn { .resume }; default { ... }` is resume-safe however the
        // `default` ends (#9425). An arm for a different CX:: type never matches
        // a warn and is skipped. A `when` whose matcher we cannot classify might
        // match a warn first, so it stays conservative (false).
        if meaningful
            .iter()
            .all(|s| matches!(s, Stmt::When { .. } | Stmt::Default(_)))
        {
            for s in &meaningful {
                match s {
                    Stmt::When { cond, body, .. } => match Self::when_cond_warn_class(cond) {
                        WhenWarnClass::Warn => return Self::control_block_body_resumes(body),
                        WhenWarnClass::OtherControl => {}
                        WhenWarnClass::Unknown => return false,
                    },
                    Stmt::Default(body) => return Self::control_block_body_resumes(body),
                    _ => unreachable!("filtered to When/Default above"),
                }
            }
            return false;
        }
        // Any `when` arm or `succeed` escapes the block via a control signal
        // (it does NOT resume) — the #3372 killer case. Reject.
        if meaningful.iter().any(|s| Self::stmt_exits_control_block(s)) {
            return false;
        }
        // The tail statement must be a `.resume` method call.
        matches!(meaningful.last(), Some(Stmt::Expr(e)) if Self::expr_is_resume_call(e))
    }

    /// The body of a `when`/`default` arm resumes iff its last meaningful
    /// statement is a `.resume` call (and it never `succeed`s before that).
    /// A tail `if`/`unless` whose taken branch ends in `.resume` also counts
    /// (`when CX::Warn { say .message; if .message ~~ /…/ { $n++; .resume } }`
    /// — META6's t/030-versions.t): the inline mechanism treats a run that
    /// falls through without resuming as resume-with-Nil, so the non-resuming
    /// branch degrades to that existing approximation instead of losing the
    /// deep continuation entirely on the resuming branch.
    fn control_block_body_resumes(body: &[Stmt]) -> bool {
        let meaningful: Vec<&Stmt> = body.iter().filter(|s| !s.is_marker()).collect();
        if meaningful.iter().any(|s| Self::stmt_exits_control_block(s)) {
            return false;
        }
        match meaningful.last() {
            Some(Stmt::Expr(e)) if Self::expr_is_resume_call(e) => true,
            Some(Stmt::If {
                then_branch,
                else_branch,
                ..
            }) => {
                let branch_resumes = |b: &[Stmt]| -> bool {
                    let m: Vec<&Stmt> = b.iter().filter(|s| !s.is_marker()).collect();
                    !m.iter().any(|s| Self::stmt_exits_control_block(s))
                        && matches!(m.last(), Some(Stmt::Expr(e)) if Self::expr_is_resume_call(e))
                };
                let else_ok = {
                    let m: Vec<&Stmt> = else_branch.iter().filter(|s| !s.is_marker()).collect();
                    m.is_empty() || branch_resumes(else_branch)
                };
                branch_resumes(then_branch) && else_ok
            }
            _ => false,
        }
    }

    fn when_cond_warn_class(cond: &Expr) -> WhenWarnClass {
        match cond {
            Expr::BareWord(name) => {
                if name == "CX::Warn" {
                    WhenWarnClass::Warn
                } else if name.starts_with("CX::") {
                    WhenWarnClass::OtherControl
                } else {
                    WhenWarnClass::Unknown
                }
            }
            _ => WhenWarnClass::Unknown,
        }
    }

    /// What a CONTROL block does with a control exception of `class`: its
    /// first `when` or `default` arm for it, else a tail `.resume` that every
    /// exception reaches. A matcher or statement we cannot read before that
    /// leaves it to the run.
    // Cost: O(s), s = statements of the block.
    fn control_block_offer(stmts: &[Stmt], class: &str) -> crate::opcode::ControlOffer {
        use crate::opcode::ControlOffer;
        for stmt in stmts.iter().filter(|s| !s.is_marker()) {
            match stmt {
                Stmt::Default(_) => return ControlOffer::Takes,
                Stmt::When {
                    cond: Expr::BareWord(name),
                    ..
                } if name == class => return ControlOffer::Takes,
                Stmt::When {
                    cond: Expr::BareWord(name),
                    ..
                } if name.starts_with("CX::") => {}
                Stmt::Expr(e) if Self::expr_is_resume_call(e) => return ControlOffer::Takes,
                Stmt::When { .. } => return ControlOffer::Unknown,
                other if Self::stmt_exits_control_block(other) => return ControlOffer::Unknown,
                // It may run before an arm that does not match.
                _ if !matches!(
                    stmts.iter().rfind(|s| !s.is_marker()),
                    Some(Stmt::Expr(e)) if Self::expr_is_resume_call(e)
                ) =>
                {
                    return ControlOffer::Unknown;
                }
                _ => {}
            }
        }
        ControlOffer::Declines
    }

    fn expr_is_resume_call(e: &Expr) -> bool {
        matches!(e, Expr::MethodCall { name, .. } if name.as_str() == "resume")
    }

    fn stmt_exits_control_block(s: &Stmt) -> bool {
        match s {
            Stmt::When { .. } => true,
            Stmt::Call { name, .. } => name.as_str() == "succeed",
            Stmt::Expr(Expr::Call { name, .. }) => name.as_str() == "succeed",
            _ => false,
        }
    }
}

/// How a `when` arm's matcher relates to a CX::Warn signal, for the
/// resume-safe classification above.
enum WhenWarnClass {
    /// Matches warns (`when CX::Warn`).
    Warn,
    /// A different CX:: control type — never matches a warn.
    OtherControl,
    /// Anything we cannot classify — stay conservative.
    Unknown,
}
