use super::*;
use crate::compiled_operator::ReductionSpec;
use crate::opcode::compound_store_sites::CompoundStore;
use crate::value::HostValueExt;
use crate::value::LiteralValueExt;
use crate::value::RegexLitValueExt;

impl Compiler {
    /// Whether `index` is the temporary that holds a compound assignment's
    /// subscript.
    // Cost: O(1).
    fn is_compound_index(index: &Expr) -> bool {
        matches!(index, Expr::Var(name) if name.starts_with("__mutsu_idx_"))
    }

    /// Lower a call to the assignment/bind operator used as a function
    /// (`infix:<=>(lvalue, val)` / `infix:<:=>(lvalue, val)`) into an ordinary
    /// assignment expression targeting `lvalue`.
    fn lower_infix_assign_call(opname: &str, target: Expr, value: Expr) -> Expr {
        let is_bind = opname == "infix:<:=>";
        let target = match target {
            Expr::Grouped(inner) => *inner,
            other => other,
        };
        match target {
            Expr::Var(name) => Expr::AssignExpr {
                name,
                expr: Box::new(value),
                is_bind,
            },
            Expr::ArrayVar(name) => Expr::AssignExpr {
                name: format!("@{}", name),
                expr: Box::new(value),
                is_bind,
            },
            Expr::HashVar(name) => Expr::AssignExpr {
                name: format!("%{}", name),
                expr: Box::new(value),
                is_bind,
            },
            Expr::Index {
                target,
                index,
                is_positional,
                ..
            } => Expr::IndexAssign {
                target,
                index,
                value: Box::new(value),
                is_positional,
                spelling: Default::default(),
            },
            // Any other lvalue shape: fall back to the generic named-sub lvalue
            // assignment helper (mirrors the parser's `assign_to_target_expr`).
            other => crate::lvalue_call::assign_callable(other, Vec::new(), value),
        }
    }

    pub(super) fn compile_expr(&mut self, expr: &Expr) {
        if self.compile_late_cell(expr) {
            return;
        }
        self.expr_depth += 1;
        if !self.enclosing_lexsubs.is_empty() {
            self.note_metaop_lexsubs(expr);
        }
        if self.implicit_underscore || self.implicit_named_underscore {
            self.note_implicit_slurpy_read(expr);
        }
        // In a `try` block or under `use fatal`, a call's Failure result is
        // thrown (rakudo's FATALIZE, #18624), unless the call is the operand
        // of a truth or definedness test (`compiler::fatalize`).
        let exempt_mark = self.fatalize_exempt.len();
        let fatalize = if self.fatalize_active() {
            let exempt = self.take_fatalize_exempt(expr);
            self.note_fatalize_exempt_operand(expr);
            !exempt && Self::is_fatalizable_call(expr)
        } else {
            false
        };
        let method_eval_scope = self.note_method_eval(expr);
        let slice_mark = self.fatal_slice_indices.len();
        let slice = self.begin_fatal_slice(expr);
        match fatalize.then(|| self.fatal_call(expr)).flatten() {
            Some(call) => self.compile_expr_inner(&call),
            None => self.compile_expr_inner(expr),
        }
        if let Some(scope) = method_eval_scope {
            self.mark_eval_site(scope);
        }
        if self.sets_declared_match_var(expr)
            && !matches!(self.code.ops.last(), Some(OpCode::TakeMatchVar))
        {
            self.code.emit(OpCode::TakeMatchVar);
        }
        if let Some(slot) = slice {
            self.fatal_slice_indices.truncate(slice_mark);
            self.emit_slice_fatalize(slot);
        }
        // A call compiled through a rewritten copy of itself was already
        // fatalized by the inner compile.
        if fatalize && !matches!(self.code.ops.last(), Some(OpCode::FatalizeCallResult)) {
            self.code.emit(OpCode::FatalizeCallResult);
        }
        // The operand exemption this expression recorded ends with it.
        self.fatalize_exempt
            .truncate(exempt_mark.min(self.fatalize_exempt.len()));
        self.expr_depth -= 1;
    }

    /// Whether `expr` calls a string method that sets `$/`, in a scope whose
    /// `$/` has a slot (a `my $/`; the methods write it by name).
    // Cost: O(1).
    fn sets_declared_match_var(&self, expr: &Expr) -> bool {
        let may_match = match expr {
            Expr::MethodCall { name, .. } => {
                *name == crate::sym!("match")
                    || *name == crate::sym!("subst")
                    || *name == crate::sym!("subst-mutate")
            }
            Expr::DynamicMethodCall { .. } => true,
            _ => false,
        };
        may_match && self.local_map.contains_key("/")
    }

    fn compile_expr_inner(&mut self, expr: &Expr) {
        // An extended identifier whose adverb value the parser could not
        // canonicalize (`$a:foo«$c»`) is finished here, against the `constant`
        // environment built by the statements compiled so far
        // (`compiler::adverb_interp`).
        if adverb_interp::expr_needs_interp(expr) {
            match self.resolve_expr_name(expr) {
                Ok(resolved) => self.compile_expr(&resolved),
                Err(err) => self.emit_adverb_name_error(&err),
            }
            return;
        }
        if let Some(resolved) = self.resolve_pad_container(expr) {
            self.compile_expr(&resolved);
            return;
        }
        if let Some(chain) = crate::chain_compare::set_relations::expand_chain(expr) {
            self.compile_expr(&chain);
            return;
        }
        match expr {
            Expr::Ast(_) => {
                debug_assert!(false, "Expr::Ast reached the compiler");
            }
            Expr::GivenPointyTopic => {
                let must_hold = self.pointy_param_must_hold.take();
                self.code.emit(OpCode::GetGivenPointyTopic { must_hold });
            }
            Expr::Whatever => {
                let idx = self.code.add_constant(Value::WHATEVER);
                self.code.emit(OpCode::LoadConst(idx));
            }
            // A `*` marked as a priming argument by the post-parse classifier
            // (`src/whatever_curry/mark.rs`, ADR-0033 Phase 2). This is a pure
            // read-direction annotation for RakuAST (`.AST` renders it as
            // `RakuAST::WhateverCode::Argument`) — it must keep compiling
            // identically to a bare `Whatever` so runtime behaviour is
            // unchanged (`(1 x *).WHAT` still autoprimes at runtime even
            // though the classifier marks that `*` `WhateverArg`).
            Expr::WhateverArg => {
                let idx = self.code.add_constant(Value::WHATEVER);
                self.code.emit(OpCode::LoadConst(idx));
            }
            Expr::HyperWhatever => {
                let idx = self.code.add_constant(Value::HYPER_WHATEVER);
                self.code.emit(OpCode::LoadConst(idx));
            }
            // ADR-0033: expand the marker into the same WhateverCode closure
            // `wrap_whatevercode` used to build eagerly in the parser, then
            // compile that closure exactly as before. No new OpCode, no new
            // runtime path.
            Expr::WhateverCurry(body, source) => {
                let declared = self.declare_thunk_variables(body, false);
                let body = declared.as_ref().unwrap_or(body);
                let closure = crate::whatever_curry::build_closure(body);
                // Only a closure built directly from this scope owns the text
                // (a `CallOn` wrapper compiles its arguments first).
                if matches!(
                    &closure,
                    Expr::Lambda {
                        is_whatever_code: true,
                        ..
                    } | Expr::AnonSubParams {
                        is_whatever_code: true,
                        ..
                    }
                ) {
                    self.pending_wc_source = source.clone();
                }
                self.compile_expr(&closure);
                self.pending_wc_source = None;
                if let Some(OpCode::MakeLambda(idx, Some(cc), true)) = self.code.ops.last() {
                    let (idx, cc) = (*idx, *cc);
                    self.whatever_closure_sites.record(expr, body, idx, cc);
                }
            }
            // `todo/tickets/chained-compare-ast-node.md`: expand the marker
            // into the same `&&`-conjunction shape the parser used to build
            // eagerly (`chain_compare::expand`, formerly
            // `build_chain_cmp_expr`), then compile that. No new OpCode, no
            // new runtime path — mirrors the `WhateverCurry` arm above.
            Expr::ChainedCompare { operands, ops } => {
                let expanded = crate::chain_compare::expand(operands, ops);
                self.compile_expr(&expanded);
            }
            // A source-preserving literal compiles exactly like its inner value;
            // the recorded source text only matters to the sink-warning pass.
            Expr::LiteralSrc(v, _) => {
                self.compile_expr(&Expr::Literal(v.clone()));
            }
            // No executing parse builds a `Spelled` wrapper (ADR-15760 §2.4), and the
            // unfinalized entries strip theirs (`ast::spelled::strip_parse_marks`); this arm only
            // keeps a leaked one from changing what a program does.
            Expr::Spelled(spelled) => {
                debug_assert!(false, "Expr::Spelled reached the compiler");
                self.compile_expr(&spelled.expr);
            }
            Expr::RegexLiteral { value, tree } => {
                // The tree is part of the AST contract, not merely parser
                // bookkeeping. Reattach it here as well so a serialized AST
                // whose Value payload predates provenance still reaches the
                // value-aware execution entry point.
                let value = value.to_value_with_tree(tree);
                // `rx/.../` constructs a Regex value. Preserve the topic
                // capture for an rx literal written directly in a closure;
                // the parser's `:=` form lowers to Expr::Literal instead and
                // is handled as an ordinary Regex value by the automatic
                // topic-capture path.
                let topic = self.regex_literal_topic_capture_for_rx(&value);
                self.compile_literal_constant_with_topic(&value, topic);
            }
            Expr::Literal(v) => self.compile_constant_value(&(v.to_value())),
            // A value the host put into the tree compiles like a literal.
            Expr::Host(v) => self.compile_constant_value(v.value()),
            // Grouped (parenthesized) expression — transparent wrapper
            Expr::Grouped(inner) => {
                // `my $l = (@a[0, 1] = 3, 4)`: a List of the elements.
                if self.compile_assigned_slice(inner) {
                    return;
                }
                self.compile_expr(inner);
                if !self.suppress_list_var_alias {
                    self.mark_trailing_slip_as_cells(inner);
                }
            }
            // Feed operator (`==>`, `<==`, `==>>`, `<<==`). Lower the deferred node
            // into its sink-call form and compile that. Nested feeds (chains) are
            // lowered recursively by `lower_feed_node`.
            Expr::Feed {
                source,
                sink,
                append,
                ..
            } => {
                if !append && self.compile_feed_tap(source, sink) {
                    return;
                }
                let lowered = super::expr_feed::lower_feed_node(
                    (**source).clone(),
                    (**sink).clone(),
                    *append,
                );
                self.compile_expr(&lowered);
            }
            // m/regex/ -- compile as $_ ~~ /regex/, matching against $_
            Expr::MatchRegex(v) => {
                self.compile_match_regex_topic(&v.to_value(), false);
            }
            Expr::MatchRegexTree { value, tree } => {
                let value = value.to_value_with_tree(tree);
                self.compile_match_regex_topic(&value, false);
            }
            Expr::MatchRegexDynamicAdverbs { .. } => {
                let (value, adverbs) = super::expr_helpers::DynamicMatchAdverbs::of(expr)
                    .expect("a dynamic m// match");
                self.compile_match_regex_dynamic(value, adverbs);
            }
            // `$?LANG` is the language handle the unit is compiled with
            // (`slang_grammar`/`slang_actions`/...), the object `$*LANG` is
            // during a slang activation. A run-time program only hands it to
            // `Raku::Compiler.parsegrammar`/`.parseactions` (Jupyter::Kernel).
            Expr::Var(name) if name == "?LANG" => {
                self.compile_expr(&Expr::Call {
                    name: Symbol::intern("__mutsu_comp_lang"),
                    args: vec![],
                    listop: false,
                });
            }
            Expr::Var(name) => {
                self.compile_expr_var(name);
            }
            Expr::ArrayVar(name) => {
                // In a method body, the array twigil form @.attr is an
                // accessor call in array context, not a lookup of a lexical
                // variable literally named @.attr. This also covers
                // @.fivenum in Dan's describe, where the method returns
                // the five values that must be slipped into a new array.
                if let Some(attr_name) = name.strip_prefix('.')
                    && !attr_name.is_empty()
                {
                    self.emit_load_self_for_accessor(&format!("@.{}", attr_name));
                    let method_idx = self.code.add_constant(Value::str(attr_name.to_string()));
                    self.code.emit(OpCode::CallMethod {
                        name_idx: method_idx,
                        arity: 0,
                        modifier_idx: None,
                        quoted: false,
                        arg_sources_idx: None,
                    });
                    let list_idx = self.code.add_constant(Value::str_from("list"));
                    self.code.emit(OpCode::CallMethod {
                        name_idx: list_idx,
                        arity: 0,
                        modifier_idx: None,
                        quoted: false,
                        arg_sources_idx: None,
                    });
                    return;
                }
                // `@CALLER::x` is `CALLER::<@x>` (#23397).
                if let Some(subscript) = pseudo_stash_store::caller_variable_as_subscript(expr) {
                    self.compile_expr(&subscript);
                    return;
                }
                // `@OUTER::a` names a lexical of an enclosing scope, exactly
                // like `$OUTER::x` / `OUTER::<@a>` (#10857).
                if let Some((bare, depth)) = Self::parse_outer_prefix(name) {
                    self.emit_outer_var_access(format!("@{bare}"), depth);
                    return;
                }
                // `@OUTERS::x`: the nearest enclosing scope declaring it.
                if let Some(bare) = Self::parse_outers_prefix(name) {
                    self.emit_outers_var_access(format!("@{bare}"));
                    return;
                }
                if let Some(bare) = name.strip_prefix("UNIT::") {
                    self.emit_unit_var_access(format!("@{bare}"));
                    return;
                }
                // A block reads the `@_` of the routine around it (`sub f(*@_) {
                // { @_.elems }() }`): a block has no `@_` of its own unless its
                // signature declares one, so it never reads the per-call
                // argument list its own call writes under that name (#13990).
                if name == "_"
                    && !self.local_map.contains_key("@_")
                    && self.enclosing_local_names.contains("@_")
                    && !self.enclosing_underscore_implicit
                    // A method body has its declaring scope's variables in its
                    // capture, by name (`declared_method_capture_envs`).
                    && !self.is_method_body
                {
                    if (self.is_routine || self.enclosing_args_past_routine)
                        && let Some(depth) = self.outers_declaring_depth("@_")
                        && self.emit_enclosing_frame_capture("@_", depth)
                    {
                        return;
                    }
                    self.emit_enclosing_params_access("@_".to_string());
                    return;
                }
                let sigiled = format!("@{}", name);
                // ADR-0039 slice 2: a plain lexical container read resolves
                // through its slot, exactly as a scalar read does. A private
                // aggregate attribute reads its cell through its slot
                // (ADR-18356 D2).
                if let Some(slot) = self
                    .container_read_slot(&sigiled)
                    .or_else(|| self.private_aggregate_attr_slot(&sigiled))
                {
                    self.code.emit(OpCode::GetLocal(slot));
                    return;
                }
                let var_name = if self.local_map.contains_key(sigiled.as_str()) {
                    sigiled
                } else {
                    self.qualify_variable_name(&format!("@{}", name))
                };
                let name_idx = self.code.add_constant(Value::str(var_name));
                self.code.emit(OpCode::GetArrayVar(name_idx));
            }
            Expr::HashVar(name) => {
                if name == "_" && self.capture_enclosing_method_named_args {
                    self.emit_enclosing_params_access("%_".to_string());
                    return;
                }
                // `%.attr` is `self.attr` in *hash* context — call the accessor and
                // coerce the result to a Hash (e.g. an `@.a = (1,2,3,4)` attribute
                // read as `%.a` yields `{1 => 2, 3 => 4}`). Mirrors the `$.attr`
                // item-context accessor in `compile_expr_var`.
                if let Some(attr_name) = name.strip_prefix('.')
                    && !attr_name.is_empty()
                {
                    self.emit_load_self_for_accessor(&format!("%.{}", attr_name));
                    let method_idx = self.code.add_constant(Value::str(attr_name.to_string()));
                    self.code.emit(OpCode::CallMethod {
                        name_idx: method_idx,
                        arity: 0,
                        modifier_idx: None,
                        quoted: false,
                        arg_sources_idx: None,
                    });
                    let hash_idx = self.code.add_constant(Value::str_from("hash"));
                    self.code.emit(OpCode::CallMethod {
                        name_idx: hash_idx,
                        arity: 0,
                        modifier_idx: None,
                        quoted: false,
                        arg_sources_idx: None,
                    });
                    return;
                }
                // `%CALLER::x` is `CALLER::<%x>` (#23397).
                if let Some(subscript) = pseudo_stash_store::caller_variable_as_subscript(expr) {
                    self.compile_expr(&subscript);
                    return;
                }
                // `%OUTER::h` -- see the `ArrayVar` twin above (#10857).
                if let Some((bare, depth)) = Self::parse_outer_prefix(name) {
                    self.emit_outer_var_access(format!("%{bare}"), depth);
                    return;
                }
                // `%OUTERS::x`: the nearest enclosing scope declaring it.
                if let Some(bare) = Self::parse_outers_prefix(name) {
                    self.emit_outers_var_access(format!("%{bare}"));
                    return;
                }
                if let Some(bare) = name.strip_prefix("UNIT::") {
                    self.emit_unit_var_access(format!("%{bare}"));
                    return;
                }
                let sigiled = format!("%{}", name);
                // ADR-0039 slice 2 — see the `ArrayVar` twin above.
                if let Some(slot) = self
                    .container_read_slot(&sigiled)
                    .or_else(|| self.private_aggregate_attr_slot(&sigiled))
                {
                    self.code.emit(OpCode::GetLocal(slot));
                    return;
                }
                let var_name = if self.local_map.contains_key(sigiled.as_str()) {
                    sigiled
                } else {
                    self.qualify_variable_name(&format!("%{}", name))
                };
                let name_idx = self.code.add_constant(Value::str(var_name));
                self.code.emit(OpCode::GetHashVar(name_idx));
            }
            Expr::ExportTermOrCall { name, call } => {
                // A bare imported-routine name in a compunit that imported
                // through a run-time `sub EXPORT` hook (#9339): prefer a term
                // the hook installed under this name, else make the call.
                let name_idx = self.code.add_constant(Value::str(name.resolve()));
                // A term a block's `use` bound in its import set (ADR-8751).
                if let Some(chain_idx) = self.lexical_import_chain_idx(*name) {
                    self.code.emit(OpCode::LexImportCall { chain_idx });
                }
                let op_idx = self
                    .code
                    .emit(OpCode::GetExportTermOrJump { name_idx, end: 0 });
                self.compile_expr(call);
                let end = self.code.ops.len() as u32;
                if let OpCode::GetExportTermOrJump { end: e, .. } = &mut self.code.ops[op_idx] {
                    *e = end;
                }
            }
            Expr::ShadowableTermKeyword { name, value } => {
                // A CORE term keyword in a compunit that imported through a
                // run-time `sub EXPORT` hook (#9047). The hook's export set is
                // not knowable here — Logic::Ternary computes the very NAMES it
                // installs from the `use` arguments — so the choice is deferred
                // to the VM, which prefers an `EXPORT`-installed binding of this
                // name and otherwise pushes the folded constant.
                let name_idx = self.code.add_constant(Value::str(name.resolve()));
                let fallback_idx = self.code.add_constant(value.to_value());
                self.code.emit(OpCode::GetShadowableTerm {
                    name_idx,
                    fallback_idx,
                });
            }
            // The unit's `EXPORT` package, not a call of its `sub EXPORT`.
            Expr::BareWord(name) if name == "EXPORT" => {
                let package = self
                    .code
                    .add_constant(Value::package(crate::sym!("EXPORT")));
                self.code.emit(OpCode::LoadConst(package));
            }
            Expr::BareWord(name) if name == "done" && !self.amp_binding_in_active_scope("done") => {
                // `done` as a bare term in expression position (e.g. the `!!`
                // branch of `$cond ?? die !! done`) is the supply/react
                // completion control flow, not an ordinary bareword. Emit
                // ReactDone so it signals instead of evaluating to a no-op string
                // (which left `whenever ... { ... !! done }` never completing).
                //
                // But a lexical `&done` in scope (a `my &done`, or a
                // `&done`/`:&done` Callable param) shadows it — see
                // todo/tickets/code-lexical-does-not-shadow-a-builtin.md.
                self.code.emit(OpCode::ReactDone);
            }
            Expr::BareWord(written) => {
                // `my Hash[Num, Str] $x .= new` calls the type by its name.
                let canonical = crate::ast::keyed_hash::canonical_name(written);
                let mut canonical = canonical.into_owned();
                // `my L[Int] $x .= new` with a `constant L = Array` that hides
                // an outer `\L`.
                if let Some((generic, _)) = canonical.split_once('[')
                    && self
                        .type_body_constant(generic)
                        .is_some_and(|constant| constant.hides_term)
                {
                    canonical = self.resolve_type_alias_constraint(&canonical);
                }
                let name = &canonical;
                if let Some(error) = self.shared_body_enum_key(name) {
                    self.emit_deferred_error(error);
                    return;
                }
                if let Some(member) = self.written_package_member(name) {
                    let name_idx = self.code.add_constant(Value::str(member));
                    self.emit_bare_word(name_idx);
                    return;
                }
                if self.emit_my_stash_read("", name)
                    || self.emit_core_revision_name(name)
                    || self.emit_pseudo_chain_bareword(name)
                {
                    return;
                }
                if self.emit_outer_bareword(name) {
                    return;
                }
                // `OUTER::OUTER::Inner` names the type that scope declares,
                // whatever a nearer scope's same-named type shadows (#18213).
                if let Some((bare, depth)) = Self::outer_qualified_bareword(name)
                    && self.outer_declared_type(bare, depth).is_some()
                {
                    self.emit_outer_var_access(bare.to_string(), depth);
                    return;
                }
                // A constant of the class body around this code hides an outer
                // one, whose binding a look-up of the bare name would find.
                if let Some(constant) = self.type_body_constant(name) {
                    if let Some(value) = &constant.value {
                        let value = value.clone();
                        let idx = self.code.add_constant(value);
                        self.code.emit(OpCode::LoadConst(idx));
                        return;
                    }
                    if let Some(qualified) = &constant.qualified {
                        let qualified = Value::str(qualified.clone());
                        let name_idx = self.code.add_constant(qualified);
                        self.emit_bare_word(name_idx);
                        return;
                    }
                    if constant.imported {
                        // The name of the term around the body is no free
                        // variable of this code.
                        let name_idx = self.code.add_constant(Value::str(name.clone()));
                        self.emit_bare_word(name_idx);
                        return;
                    }
                }
                // `nqp::const::*` names are compile-time integer constants
                // (binary read/write size/endian flags — see nqp_forms.rs).
                if let Some(n) = super::nqp_forms::nqp_const_value(name) {
                    let idx = self.code.add_constant(Value::int(n));
                    self.code.emit(OpCode::LoadConst(idx));
                    return;
                }
                // The no-paren 0-arg `nqp::` op term (`my $t = nqp::time;`,
                // written that way throughout rakudo's own Test.rakumod) is the
                // same primitive as the parenthesized call, so it compiles to
                // the same opcode with the op resolved here. `exec_get_bare_word_op`
                // otherwise re-stripped the prefix and re-walked the dispatch
                // chain by name on every read.
                if let Some(id) = name
                    .strip_prefix(crate::symbol::NQP_OP_PREFIX)
                    .and_then(crate::nqp_op_ids::nqp_op_id)
                {
                    self.code.emit(OpCode::NqpOp { id, arity: 0 });
                    return;
                }
                // A bare `decode` naming a lexical `my &decode` -- this scope's
                // or an enclosing one's -- is a call of it with no arguments,
                // as `decode()` is; the parser leaves it a bare word when the
                // declaration follows the use (CBOR::Simple's decoders). As a
                // call it is recorded as a free `&decode`, so a closure
                // captures the declaring frame's binding (#18248).
                // `self` is no call of a `&self`: only `self()` is.
                if !name.contains("::")
                    && name != "self"
                    && !self.names_sigilless_binding(name)
                    && !self.names_term_constant(name)
                    && self.names_lexical_code_var(name)
                    // `class Foo {}; my &Foo = ...`: the bare word is the type.
                    && !super::compile_inputs::is_user_declared_type(name)
                {
                    self.compile_expr(&Expr::Call {
                        name: Symbol::intern(name),
                        args: Vec::new(),
                        listop: false,
                    });
                    return;
                }
                if let Some(registered) = self.unit_scoped_type_at_site(name) {
                    let ty = Value::package(Symbol::intern(&registered));
                    let idx = self.code.add_constant(ty);
                    self.code.emit(OpCode::LoadConst(idx));
                    return;
                }
                // `UNIT::errno` naming a lexical class declared in
                // this compunit is that class, read by its bare name so a
                // closure (a `Proxy` FETCH) captures the binding.
                if let Some(bare) = name.strip_prefix("UNIT::").filter(|bare| {
                    !bare.contains("::") && self.lexical_types_in_scope.contains(*bare)
                }) {
                    let name_idx = self.code.add_constant(Value::str(bare.to_string()));
                    self.emit_lexical_type_read(name_idx);
                    return;
                }
                // A name this scope's `use X` declared as the package `X`
                // (#15806): the package, past a sigilless `\X` of an outer scope.
                if self.use_declared_names.contains(name.as_str()) {
                    let idx = self.code.add_constant(Value::package(Symbol::intern(name)));
                    self.code.emit(OpCode::LoadConst(idx));
                    return;
                }
                if let Some(full) = self.split_body_enum_key(name) {
                    self.compile_expr(&Expr::BareWord(full));
                    return;
                }
                // The key of an enum that this scope declares further on, past
                // a constant or a `\x` of a scope around it.
                if let Some(registered) = self.enum_key_over_term(name) {
                    let name_idx = self.add_written_word(name, &registered);
                    self.emit_bare_word_over_scalar(name_idx);
                    return;
                }
                // A lexical type an enclosing block declared, read from a
                // closure or method body (#17711, #18327): the type-only
                // binding, read by name so the closure captures the declaring
                // scope's type rather than resolving the name wherever it
                // runs, and a same-named scalar keeps the bare key.
                if let Some(Some(registered)) = self.class_body_type(name) {
                    let registered = registered.to_string();
                    if registered.contains('\u{0}') {
                        let ty = Value::package(Symbol::intern(&registered));
                        let idx = self.code.add_constant(ty);
                        self.code.emit(OpCode::LoadConst(idx));
                    } else {
                        let name_idx = self.add_written_word(name, &registered);
                        self.emit_bare_word(name_idx);
                    }
                    return;
                }
                if self.reads_enclosing_lexical_type(name) {
                    if let Some(registered) = self.enclosing_declared_type_at_site(name) {
                        let idx = self
                            .code
                            .add_constant(Value::package(Symbol::intern(&registered)));
                        self.code.emit(OpCode::LoadConst(idx));
                        return;
                    }
                    if self.emit_written_type(name) {
                        return;
                    }
                    let key = crate::term_names::lexical_type_key(name);
                    let name_idx = self.code.add_constant(Value::str(key));
                    self.emit_read_by_name(name_idx);
                    return;
                }
                // A lexical type shadowing an enclosing constant (#11517): the
                // type's own `MY::` binding, read by name so a nested closure
                // captures it. `GetBareWord` would find the constant's term key.
                if (self.lexical_type_shadows.contains(name.as_str())
                    || self.type_outlives_constant(name))
                    && !self.sigilless_locals.contains(name.as_str())
                    && !self.enclosing_sigilless.contains(name.as_str())
                    && !self.names_package_type(name)
                {
                    if self.emit_written_type(name) {
                        return;
                    }
                    let name_idx = self.code.add_constant(Value::str(name.clone()));
                    self.emit_lexical_type_read(name_idx);
                    return;
                }
                // An in-scope `constant` with a compile-time scalar value is read
                // straight from the constant pool (ADR-0006 §2.2) instead of a
                // GetLocal / GetBareWord package lookup.
                if let Some(value) = self.constant_value(name).cloned() {
                    let idx = self.code.add_constant(value);
                    self.code.emit(OpCode::LoadConst(idx));
                    return;
                }
                if self.sigilless_locals.contains(name.as_str()) {
                    // A sigilless binding (`my \x`, a `\x` parameter, a `-> \x`
                    // pointy parameter) lives under its term key (ADR-12441), so a
                    // same-named `$x` never hides it. It IS the variable even when
                    // the name coincides with a native lowercase type (`my \str`,
                    // an `Int \ch` param). One without a slot of its own (a
                    // `for` loop's `-> \i`, bound by name) is read by name.
                    let key = crate::term_names::term_key(name);
                    if let Some(&slot) = self.local_map.get(key.as_str()) {
                        self.code.emit(OpCode::GetLocal(slot));
                    } else {
                        let name_idx = self.code.add_constant(Value::str(key));
                        self.emit_read_by_name(name_idx);
                    }
                } else if let Some(slot) = self.term_constant_slot(name) {
                    // An in-scope sigil-less constant lives in its own
                    // term-namespace slot (#9962): a same-named `$b` — even one
                    // declared later, or a parameter of this very routine —
                    // cannot shadow it.
                    self.code.emit(OpCode::GetLocal(slot));
                } else if self.reads_own_type_capture(name) {
                    // This routine's own `::T` (or its role's type
                    // parameter): the binding the call made, not the
                    // bareword resolution chain.
                    let name_idx = self.code.add_constant(Value::str(name.clone()));
                    self.code.emit(OpCode::GetTypeCapture(name_idx));
                } else if self.in_closure_body_for_type_capture(name) {
                    // A type capture (`::T`) of an ENCLOSING routine, read from a
                    // nested closure: a by-name read `compute_free_vars` records
                    // as a free variable, so the closure captures the type its
                    // creating frame bound instead of the caller's `T`.
                    let name_idx = self.code.add_constant(Value::str(name.clone()));
                    self.emit_enclosing_type_capture_read(name_idx);
                } else if self.in_eval_unit
                    && self.runtime_current_package() == "GLOBAL"
                    && !self.in_unit_package
                    && self.eval_outer_term_names.contains(name.as_str())
                    && self.lexical_types_in_scope.contains(name.as_str())
                {
                    // A lexical type declared by EVAL wins over a term that
                    // its caller bound under the same name. Its type-only key
                    // is distinct from a same-named scalar. Package-local
                    // lexical types instead use qualified keys.
                    let key = crate::term_names::lexical_type_key(name);
                    let name_idx = self.code.add_constant(Value::str(key));
                    self.emit_read_by_name(name_idx);
                } else if self.in_eval_unit
                    && self.eval_outer_term_names.contains(name.as_str())
                    && self.class_names_current_scope.contains(name.as_str())
                {
                    // A package class declared in this unit names that class,
                    // even if the caller of EVAL has a sigilless term with
                    // the same spelling.
                    let idx = self.code.add_constant(Value::package(Symbol::intern(name)));
                    self.code.emit(OpCode::LoadConst(idx));
                } else if self.enclosing_sigilless.contains(name.as_str()) {
                    // A sigilless binding (`\thing`, `my \x`) from an ENCLOSING
                    // scope, read here from a nested — possibly escaping — closure.
                    // It IS the variable, so emit a by-name global read of its
                    // term key: GetGlobal is in `op_name_const_idx`, so
                    // `compute_free_vars` records it as a free variable and the
                    // closure captures the enclosing frame's slot value. A plain
                    // GetBareWord would not be captured and would degrade to the
                    // literal string once the creating frame returns (escaping
                    // closure / `.^add_method` method body). This holds even when
                    // the name coincides with a builtin type (`\str`): a
                    // module sub's `Str \str` parameter must not read the `str`
                    // TYPE OBJECT (String::Rotate's `sub rotate`).
                    let key = crate::term_names::term_key(name);
                    let name_idx = self.code.add_constant(Value::str(key));
                    self.emit_read_by_name(name_idx);
                } else if self.reads_outer_term_constant(name) {
                    // A sigil-less constant of an ENCLOSING scope (a module's
                    // `my constant DAYS = (...)` read from its subs). It lives
                    // under its term key in the enclosing frame, exactly like
                    // an enclosing `my \x`, so it is read the same way: a
                    // by-name read of the term key that `compute_free_vars`
                    // captures. The bareword resolution chain it used to take
                    // re-derived the answer on every read, and its cost grew
                    // with the calling context (App::Moneymoor's `valid-date`,
                    // ~0.5 ms per read inside `compute`).
                    let key = crate::term_names::term_key(name);
                    self.emit_outer_term_constant_read(key);
                } else if let Some(registered) = self.enclosing_declared_type_at_site(name) {
                    // A closure binds a type at its definition site. A later
                    // `my \X` in the creating block must not retarget that
                    // closure's bare `X` when the closure is called (#19642).
                    let idx = self
                        .code
                        .add_constant(Value::package(Symbol::intern(&registered)));
                    self.code.emit(OpCode::LoadConst(idx));
                } else if let Some(&slot) = self.local_map.get(name.as_str()) {
                    if self.constant_vars_in_scope.contains(name.as_str())
                        || name == "self"
                        || name == "__ANON_STATE#"
                    {
                        // In-scope constants: the bare word IS the variable, so
                        // read directly from the local slot. (Out-of-scope
                        // constants fall through to GetBareWord, which resolves
                        // them as `our`-scoped package globals.)
                        self.code.emit(OpCode::GetLocal(slot));
                    } else if crate::compile_shared::is_builtin_type(name) {
                        let name_idx = self.code.add_constant(Value::str(name.clone()));
                        self.emit_bare_word(name_idx);
                    } else {
                        // The local is a `$`-sigiled variable — a bare word with the
                        // same name should resolve as a type/package, not the variable.
                        // The op says so: the runtime cannot tell the scalar's `env`
                        // entry from a term's by the plain key (#11898).
                        let name_idx = self.code.add_constant(Value::str(name.clone()));
                        self.emit_bare_word_over_scalar(name_idx);
                    }
                } else if name != "self"
                    && (self.enclosing_local_names.contains(name.as_str())
                        || self.types_beside_scalars.contains(name.as_str()))
                {
                    // (`self` of the method around is the invocant, not a
                    // `$self` that the word would have to look past.)
                    // No sigilless binding of the name is in scope (checked above),
                    // so the same-named local of an ENCLOSING frame is a
                    // `$`-sigiled variable: the bare word is not that variable
                    // (`my $bar = 3; sub f { bar }`).
                    let name_idx = match self.written_type_word(name) {
                        Some(registered) => self.add_written_word(name, &registered),
                        None => self.code.add_constant(Value::str(name.clone())),
                    };
                    self.emit_bare_word_over_scalar(name_idx);
                } else if !crate::compile_shared::is_builtin_type(name)
                    && self
                        .local_map
                        .contains_key(crate::symbol::amp_sym(Symbol::intern(name)).as_str())
                {
                    // The `&name` of a block that has ended (a visible one was
                    // called above): the word is undeclared unless it names
                    // something else (`{ my &f = {1} }; enum E <f>; f`).
                    let routine = Symbol::intern(name);
                    if self.lexical_import_chain_idx(routine).is_some() {
                        self.compile_expr(&Expr::Call {
                            name: routine,
                            args: Vec::new(),
                            listop: true,
                        });
                    } else {
                        let name_idx = self.code.add_constant(Value::str(name.clone()));
                        self.emit_bare_word_over_scalar(name_idx);
                    }
                } else if !self.closed_code_vars.is_empty()
                    && !crate::compile_shared::is_builtin_type(name)
                    && self
                        .closed_code_vars
                        .contains(crate::symbol::amp_sym(Symbol::intern(name)).as_str())
                {
                    self.compile_expr(&Expr::Call {
                        name: Symbol::intern(name),
                        args: Vec::new(),
                        listop: true,
                    });
                } else if !self.emit_written_type(name) {
                    let name_idx = self.code.add_constant(Value::str(name.clone()));
                    // A bare `g` naming a routine a block-scoped `use` bound is
                    // a call of it (ADR-8751); the RakuAST lowering spells an
                    // argument-less call this way.
                    if let Some(chain_idx) = self.lexical_import_chain_idx(Symbol::intern(name)) {
                        self.code.emit(OpCode::LexImportCall { chain_idx });
                    }
                    self.emit_bare_word(name_idx);
                }
            }
            Expr::PseudoStash(name) => {
                let rewritten = self.block_relative_caller_stash(name);
                let name = rewritten.as_ref().unwrap_or(name);
                if let Some(owner) = self.class_body_stash_type(name) {
                    self.compile_expr(&Expr::MethodCall {
                        target: Box::new(Expr::BareWord(owner.to_string())),
                        name: Symbol::intern("WHO"),
                        args: Vec::new(),
                        modifier: None,
                        quoted: false,
                        sugar: false,
                    });
                } else if !self.emit_lexical_stash(name) {
                    let name_idx = self.stash_name_constant(name);
                    self.code.emit(OpCode::GetPseudoStash(name_idx));
                }
            }
            Expr::Unary { op, expr, .. } => {
                self.compile_expr_unary(op, expr);
            }
            // The prefix form numifies its bound (a Seq counts its items),
            // which the infix form refuses. Keep the direct range opcode for a
            // literal number, which is its own bound.
            Expr::Binary {
                right,
                op: crate::token_kind::TokenKind::DotDotCaret,
                form: crate::ast::BinaryForm::CaretPrefix,
                ..
            } if !matches!(
                right.as_ref(),
                Expr::Literal(value) if value.as_int().is_some()
            ) =>
            {
                self.compile_expr(right);
                self.code.emit(OpCode::UptoRange);
            }
            Expr::Binary {
                left, op, right, ..
            } => {
                self.compile_expr_binary(expr, left, op, right);
            }
            Expr::Ternary {
                cond,
                then_expr,
                else_expr,
            } => {
                self.compile_expr(cond);
                let jump_else = self.code.emit(OpCode::JumpIfFalse(0));
                self.compile_expr(then_expr);
                let jump_end = self.code.emit(OpCode::Jump(0));
                self.code.patch_jump(jump_else);
                self.compile_expr(else_expr);
                self.code.patch_jump(jump_end);
            }
            Expr::ArrayLiteral(elems) => {
                // ADR-0067's argument producer, relayed: when this list literal
                // IS the argument list of a parser-rewritten named-sub lvalue
                // (`f($c.v) = 9`), each element is that routine's positional
                // argument. Read-and-clear before compiling anything, so a
                // nested list inside an element is not marked as well.
                let rw_arg_callee = self.pending_rw_arg_list_callee.take();
                let named_arg_list = std::mem::take(&mut self.pending_named_arg_list);
                let code_arg_list = std::mem::take(&mut self.pending_code_arg_list);
                let is_arg_list = named_arg_list || rw_arg_callee.is_some();
                if !is_arg_list && let Some(call) = self.lexical_comma_call(elems) {
                    return self.compile_expr(&call);
                }
                let is_root_list = self.expr_depth <= 1;
                // Elements are stored into the list -> a closure element escapes.
                let deferred_slips = if is_arg_list {
                    Self::deferred_slips(elems)
                } else {
                    Self::list_slips(elems)
                };
                let late_hoists = deferred_slips.is_empty() && self.hoist_assigned_elements(elems);
                let slip_cells = !std::mem::take(&mut self.slip_elements_copied)
                    && !self.suppress_list_var_alias;
                self.with_escape(true, |c| {
                    let mut seed = None;
                    for (elem_idx, elem) in elems.iter().enumerate() {
                        // `$x ,= 4`: the container of `$x`, or `()` in place
                        // of an undefined value.
                        if let Some(identity) = seed.take() {
                            c.code.emit(OpCode::MetaAssignIdentity(identity));
                        }
                        let elem = match elem {
                            Expr::Unary {
                                op: TokenKind::MetaAssignIdentity(identity),
                                expr,
                                ..
                            } if *identity == crate::token_kind::MetaAssignIdentity::EmptyList => {
                                seed = Some(*identity);
                                expr
                            }
                            elem => elem,
                        };
                        if c.compile_deferred_slip(&deferred_slips, elem_idx, elem) {
                            continue;
                        }
                        // ... and it holds an array/hash ELEMENT's container for
                        // the same reason: rakudo's
                        // `my @a = 1, 2; my (\p, \q) := (@a[0], @a[1]); p = 9`
                        // writes `[9 2]`. An `Expr::Index` has no source NAME for
                        // the `WrapVarRef` tag below, so compile it the way a `:=`
                        // bind to a subscript does and let the element reference
                        // itself reach `MakeArray` -- a `ContainerRef` is a scalar
                        // item, so it never flattens, and every reader derefs it.
                        // The reference is a DEFERRED vivification token, which is
                        // what keeps `my @a; (@a[5],)` from growing `@a` while a
                        // later write through the alias still does (rakudo:
                        // `[Any, Any, Any, Any, Any, 9]`).
                        if rw_arg_callee.is_none()
                            && !c.suppress_list_var_alias
                            && c.compile_list_choice_element(elem)
                        {
                            continue;
                        }
                        let element_ref =
                            matches!(elem, Expr::Index { .. } | Expr::MultiDimIndex { .. })
                                && !c.suppress_list_var_alias;
                        let saved_autoviv = c.scalar_bind_autovivify;
                        let saved_terminal = c.bind_terminal;
                        let saved_raw_list_elem = c.raw_list_elem_terminal;
                        if element_ref {
                            c.scalar_bind_autovivify = true;
                            c.bind_terminal = true;
                            // An element of an immutable List has no container
                            // of its own, so the list holds the bare value
                            // (`sub f(@x) { (@x[0], 1) }` with a List `@x`:
                            // `.head` of `<b c>` flattens into a slurpy).
                            c.raw_list_elem_terminal = true;
                        }
                        // A comma list at statement root is in sink context, and rakudo
                        // sinks each of its elements: an `nqp::while` there runs eagerly
                        // (Math::Combinatorics' `(my $j := $!k), nqp::while(...), ...`)
                        // instead of building a lazy Seq nobody pulls.
                        // The line marker of `use Test` is no named argument of a
                        // called block: it stays the plain Pair it was.
                        if named_arg_list
                            && matches!(elem, Expr::Binary { op, .. } if *op == crate::token_kind::TokenKind::FatArrow)
                            && !(code_arg_list && Self::is_callsite_line_marker(elem))
                        {
                            c.mint_named_pair = true;
                        }
                        if is_arg_list {
                            c.note_slip_argument(elem);
                        }
                        // A list literal keeps the containers a list in it holds.
                        let cells = (!c.suppress_list_var_alias)
                            .then(|| c.core_list_cells(elem, super::list_item_cells::kept_source))
                            .flatten();
                        let elem = cells.as_ref().unwrap_or(elem);
                        if is_root_list && Self::is_nqp_loop_call(elem) {
                            c.with_stmt_root(|c| c.compile_expr(elem));
                        } else {
                            c.compile_expr(elem);
                        }
                        c.scalar_bind_autovivify = saved_autoviv;
                        c.bind_terminal = saved_terminal;
                        c.raw_list_elem_terminal = saved_raw_list_elem;
                        if slip_cells {
                            c.mark_trailing_slip_as_cells(elem);
                        }
                        if let Some(callee) = rw_arg_callee.as_deref() {
                            c.maybe_promote_attr_arg_read(elem);
                            c.mark_arg_as_rw_container_candidate(callee, elem_idx as u32, elem);
                        } else if !c.suppress_list_var_alias && Self::is_accessor_shaped_source(elem)
                        {
                            // `($obj.attr, 3)`: an `is rw` accessor hands the
                            // list the attribute's container (#23146).
                            c.mark_trailing_method_call_as_accessor_ref();
                        }
                        // A List (`($a, $b)`) holds the *container* of each scalar
                        // variable element, not a snapshot of its value: a later
                        // mutation of `$a` is visible when the List is read
                        // (`my $l = ($a, $a); $a = 99; say $l` -> `(99 99)`; see
                        // traps.rakudoc "list-element container aliasing"). Tag the
                        // element with its source name via `WrapVarRef`; `MakeArray`
                        // boxes the named local into a shared `ContainerRef` cell.
                        // Consumers that decontainerize (`@arr = (...)`, param
                        // binding, single-scalar push) deref the cell to its value.
                        // Parentheses do not decontainerize: `(($x), 2)`
                        // holds `$x` too (#18230).
                        let mut alias_elem = elem;
                        while let Expr::Grouped(inner) = alias_elem {
                            alias_elem = inner;
                        }
                        let dollar_scalar = Self::scalar_container_alias_name(alias_elem).is_some();
                        if let Some(name) = Self::scalar_container_alias_name(alias_elem)
                            .map(str::to_string)
                            // A SIGILLESS lexical (`\c`, `my \y := ...`) names the
                            // same kind of storage a `$`-sigiled one does, but the
                            // parser spells it `Expr::BareWord` — which is also how
                            // a type name is spelled, so only its presence in
                            // `local_map` settles it. Without the tag, an lvalue
                            // call's argument list (`leaf(c) = 1`, lowered to
                            // `__mutsu_assign_named_sub_lvalue("leaf", (c), 1)`)
                            // handed `leaf`'s `\c` a bare value with no source
                            // name, so the binder marked it a readonly non-lvalue
                            // and the assignment died with "Cannot modify an
                            // immutable Int (0)" — the `$`-sigiled spelling of the
                            // same call worked. Crane reaches this on every
                            // `Crane::In.in(container, @path) = $value` inside a
                            // `\container` routine.
                            .or_else(|| c.sigilless_local_container_name(alias_elem))
                            // `(&c, 1)`: the variable `&c`.
                            .or_else(|| {
                                (!is_arg_list).then(|| c.code_variable_key(alias_elem)).flatten()
                            })
                            // ...and so does a `my $x = v` declaration among
                            // the elements (`(my $s = 0; $s = 5; 1)`): its
                            // value is the declared Scalar (#18230).
                            .or_else(|| {
                                c.scalar_decl_container_name(alias_elem).map(str::to_string)
                            })
                            // `($n = 3, 1)`: an assignment is its target too.
                            .or_else(|| {
                                Self::assigned_scalar_name(alias_elem)
                                    .filter(|_| !c.leaves_native_value(alias_elem))
                                    .map(str::to_string)
                            })
                            && !c.suppress_list_var_alias
                        {
                            // A readonly `$` variable has no container: the
                            // list holds its value, and `(...)[0] = 1` dies.
                            if dollar_scalar
                                && !is_arg_list
                                && !code_arg_list
                                && name != "_"
                                && c.is_readonly_scalar_param(&name)
                            {
                                continue;
                            }
                            // `$0` is no container either: the list a repeated
                            // group gives is not one item (`flat $0, 1`).
                            if dollar_scalar
                                && !is_arg_list
                                && !code_arg_list
                                && name.bytes().all(|b| b.is_ascii_digit())
                            {
                                continue;
                            }
                            c.emit_wrap_var_ref(&name);
                            // A relayed lvalue-call argument binds the `$`
                            // variable's Scalar even when it holds an
                            // aggregate (#11077).
                            if (rw_arg_callee.is_some() || code_arg_list) && dollar_scalar {
                                c.code.emit(OpCode::CaptureRwArgCell);
                            }
                        } else if Self::expr_is_scalar_var(elem) {
                            c.code.emit(OpCode::Itemize);
                        }
                    }
                });
                if late_hoists {
                    self.reread_assigned_elements(elems);
                }
                if slip_cells {
                    self.emit_deferred_slip_cells(&deferred_slips);
                }
                self.emit_comma_list(elems.len() as u32, &deferred_slips, is_arg_list);
            }
            Expr::BracketArray(elems, trailing_comma) => {
                match elems.as_slice() {
                    [Expr::ArrayLiteral(items)]
                        if !trailing_comma
                            && let Some(items) = super::list_item_cells::stored_items(items) =>
                    {
                        self.compile_expr_bracket_array(&[Expr::ArrayLiteral(items)], false);
                    }
                    // The slice alone in `[ ]` is taken apart.
                    [_] if !trailing_comma => {
                        self.compile_expr_bracket_array(elems, *trailing_comma);
                    }
                    _ => {
                        let kept = super::list_item_cells::stored_items(elems);
                        let elems = kept.as_ref().unwrap_or(elems);
                        self.compile_expr_bracket_array(elems, *trailing_comma);
                    }
                }
            }
            Expr::CaptureLiteral(items, _) => {
                self.with_escape(true, |c| {
                    for item in items {
                        // `\(($a))` captures what `\($a)` does.
                        let item = Self::peel_variable_parens(Self::peel_assign_parens(item));
                        // A named scalar-var element (`\(:$a)` -> `a => $a`)
                        // captures the variable's container too, so `$c<a>` aliases
                        // `$a`. Compile key + value, tag the value with WrapVarRef,
                        // then MakePair; MakeCapture boxes the named local.
                        if let Expr::Binary { op, left, right, .. } = item
                            && *op == crate::token_kind::TokenKind::FatArrow
                            && let Expr::Var(name) = right.as_ref()
                            && !name.contains("::")
                        {
                            c.compile_expr(left);
                            c.compile_expr(right);
                            c.emit_wrap_var_ref(name);
                            c.code.emit(OpCode::MakeNamedArg {
                                readonly: c.is_readonly_param_operand(right),
                                lazy: false,
                            });
                            continue;
                        }
                        // A named element whose value isn't a bare variable
                        // (`\(apples => (red => 2))`) still needs the named
                        // (`MakeNamedArg`) flavour so `exec_make_capture_op`
                        // routes it into the Capture's named lane rather than
                        // the positional one (ADR-0021 I5: it classifies by
                        // the marker, same as every other consumer).
                        if matches!(item, Expr::Binary { op, .. } if *op == crate::token_kind::TokenKind::FatArrow)
                        {
                            c.mint_named_pair = true;
                        } else if c.compile_kept_container(item) {
                            continue;
                        } else if matches!(item, Expr::Index { .. } | Expr::MultiDimIndex { .. }) {
                            // `\(@a[0])` captures the element's container.
                            c.compile_element_reference(item);
                            continue;
                        }
                        c.note_slip_argument(item);
                        c.compile_expr(item);
                        c.mark_capture_slip(item);
                        // A plain scalar variable positional (`\($a)`) captures the
                        // variable's *container*, so `$c[0]` aliases `$a` and
                        // `$c[0]++` writes through. Tag it with its source name via
                        // WrapVarRef; MakeCapture boxes the named local into a shared
                        // cell. Non-variable items capture by value.
                        // A readonly parameter is a value: nothing writes it.
                        if c.is_readonly_param_operand(item) {
                            continue;
                        }
                        if let Expr::Var(name) = item
                            && !name.contains("::")
                        {
                            c.emit_wrap_var_ref(name);
                        } else if let Some(name) = c.scalar_decl_container_name(item) {
                            // `\(my $w = 4)` captures the declared variable.
                            c.emit_wrap_var_ref(name);
                        } else if let Some(name) = c.sigilless_local_container_name(item) {
                            // `\(x)`: whatever container the term names.
                            c.emit_wrap_var_ref(&name);
                        }
                    }
                });
                let slips = items
                    .iter()
                    .take(32)
                    .enumerate()
                    .filter(|(_, item)| super::deferred_slip::slip_operand(item).is_some())
                    .fold(0, |mask, (i, _)| mask | (1 << i));
                let readonly = items
                    .iter()
                    .take(32)
                    .enumerate()
                    .filter(|(_, item)| {
                        matches!(item, Expr::Var(_)) && self.is_readonly_param_operand(item)
                    })
                    .fold(0, |mask, (i, _)| mask | (1 << i));
                self.code.emit(OpCode::MakeCapture {
                    count: items.len() as u32,
                    slips,
                    readonly,
                });
            }
            // `$_ .= meth` / `.=meth`: compile the method result, then
            // `TopicDotAssign` (assigns `$_` bypassing the whole-container
            // read-only mark and writes through to a container topic source).
            Expr::TopicDotAssign(call) => {
                if matches!(call.as_ref(), Expr::HyperMethodCall { .. }) {
                    self.compile_hyper_method_assign(&Expr::Var("_".to_string()), call);
                    return;
                }
                self.compile_expr(call);
                let name_idx = self.code.add_constant(Value::str("_".to_string()));
                self.code.emit(OpCode::TopicDotAssign(name_idx));
            }
            // The assignment operator called as a function: `infix:<=>($x, 0)`
            // and `&infix:<=>.($x, 0)` (CallOn) mean `$x = 0`. `infix:<=>` is a
            // reserved special form handled by the compiler, so lower the call to
            // an ordinary assignment (which binds arg0 as an lvalue and applies
            // type checks). Same for the bind form `infix:<:=>`.
            // `$x.map({ $_ })` read for the containers `$x` holds.
            Expr::Call { .. } if super::list_item_cells::held_cells_call(expr).is_some() => {
                if let Some((held, cells)) = super::list_item_cells::held_cells_call(expr) {
                    self.compile_expr(held);
                    if let Some(name) = super::list_item_cells::held_variable_list(expr)
                        && Self::is_plain_lexical_name(name)
                        && !self.is_readonly_param_operand(held)
                    {
                        self.emit_list_of_variable(name);
                    }
                    // A slice is the `List` of the elements' own cells.
                    self.mark_trailing_index_as_invocant_ref(held, false, true, false);
                    self.code.emit(OpCode::HeldCells(cells));
                }
            }
            // A `.map` block with its value handed out as a container, beside
            // the block as written; `compile_expr_method_generic` picks.
            Expr::Call { .. } if super::list_item_cells::own_map_blocks(expr).is_some() => {
                if let Some((block, _)) = super::list_item_cells::own_map_blocks(expr) {
                    self.compile_expr(block);
                }
            }
            // `push @c, @a[0, 1]`: as the method call.
            Expr::Call { name, args, listop }
                if (*name == crate::sym!("push") || *name == crate::sym!("unshift"))
                    && let Some(args) = super::list_item_cells::stored_items(args) =>
            {
                self.compile_expr(&Expr::Call {
                    name: *name,
                    args,
                    listop: *listop,
                });
            }
            Expr::Call { name, args, .. }
                if self.in_when_block && *name == crate::sym!("succeed") =>
            {
                self.compile_expr(&Self::succeed_of_when_block(args.clone()));
            }
            Expr::Call { name, args, .. }
                if let Some(infix) = self.native_infix_call(*name, args) =>
            {
                self.compile_expr(&infix);
            }
            // `list($a, $b)` is the List `($a, $b)`.
            Expr::Call { name, .. }
                if *name == crate::sym!("list")
                    && !self.routine_name_taken(*name, "list")
                    && let Some(items) = super::list_item_cells::listed_items(expr) =>
            {
                self.compile_expr(&items);
            }
            // `slip($a, $b)` is the Slip of the List `($a, $b)`, which holds
            // the variables' containers.
            Expr::Call { name, args, listop }
                if *name == crate::sym!("slip")
                    && args.len() > 1
                    && !self.routine_name_taken(*name, "slip")
                    && !args.iter().any(|arg| {
                        super::deferred_slip::slip_operand(arg).is_none()
                            && Self::is_named_arg_expr(arg)
                    }) =>
            {
                self.compile_expr(&Expr::Call {
                    name: *name,
                    args: vec![Expr::ArrayLiteral(args.clone())],
                    listop: *listop,
                });
            }
            Expr::Call { .. } if super::list_item_cells::kept_slice(expr).is_some() => {
                if let Some(slice) = super::list_item_cells::kept_slice(expr) {
                    self.compile_expr(slice);
                    self.keep_slice_containers(slice);
                }
            }
            Expr::Call { .. } if super::list_item_cells::listed_cells_call(expr).is_some() => {
                if let Some((list, cells)) = super::list_item_cells::listed_cells_call(expr) {
                    self.compile_expr(list);
                    self.code.emit(OpCode::HeldCells(cells));
                }
            }
            Expr::Call { name, args, .. }
                if let Some(mutsu_syntax::unpack_check::CheckParts {
                    value,
                    signature,
                    min,
                    max,
                    rw,
                }) = mutsu_syntax::unpack_check::check_parts(name, args) =>
            {
                // The Signature is made only for a value the counts alone do
                // not settle.
                let certain = max != mutsu_syntax::unpack_check::BINDER_ONLY;
                let settled = certain.then(|| {
                    self.compile_expr(value);
                    self.code.emit(OpCode::UnpackFits { min, max, rw });
                    let bind = self.code.emit(OpCode::JumpIfFalse(0));
                    self.code.emit(OpCode::LoadNil);
                    let done = self.code.emit(OpCode::Jump(0));
                    self.code.patch_jump(bind);
                    done
                });
                self.compile_expr(value);
                self.compile_expr(signature);
                self.code.emit(OpCode::UnpackCheck { min, max, rw });
                if let Some(done) = settled {
                    self.code.patch_jump(done);
                }
            }
            Expr::Call { name, args, .. }
                if let Some((value, key, exists)) =
                    mutsu_syntax::unpack_check::named_part_call(name, args) =>
            {
                self.compile_expr(value);
                let name_idx = self.code.add_constant(Value::str(key.to_string()));
                self.code.emit(OpCode::UnpackNamed { name_idx, exists });
            }
            Expr::Call { name, args, .. }
                if args.len() == 2 && matches!(name.as_str(), "infix:<=>" | "infix:<:=>") =>
            {
                let lowered =
                    Self::lower_infix_assign_call(name.as_str(), args[0].clone(), args[1].clone());
                self.compile_expr(&lowered);
            }
            Expr::Call { name, args, listop }
                if matches!(name.as_str(), "map" | "grep" | "first")
                    && let [block, lists @ ..] = args.as_slice()
                    && let Some(lists) = self.lists_of_written_items(block, lists) =>
            {
                let mut args = vec![block.clone()];
                args.extend(lists);
                self.compile_expr(&Expr::Call {
                    name: *name,
                    args,
                    listop: *listop,
                });
            }
            Expr::Call { name, args, listop }
                if self.unit_writes.pair_values
                    && matches!(name.as_str(), "sort" | "reverse")
                    && let [list @ Expr::HashVar(_)] = args.as_slice()
                    && let Some(pairs) =
                        super::list_item_cells::pairs_source(list, name.as_str()) =>
            {
                self.compile_expr(&Expr::Call {
                    name: *name,
                    args: vec![pairs],
                    listop: *listop,
                });
            }
            Expr::Call { name, args, .. }
                if let Some(call) = self.assign_operator_call(name.as_str(), args) =>
            {
                self.compile_expr(&call);
            }
            Expr::CallOn { target, args }
                if let Expr::CodeVar(name) = target.as_ref()
                    && let Some(call) = self.assign_operator_call(name, args) =>
            {
                self.compile_expr(&call);
            }
            Expr::CodeVar(name) if let Some(block) = self.assign_operator_block(name) => {
                self.compile_expr(&block);
            }
            // Container identity called as a function: `infix:<=:=>($a, $b)`
            // and `&[=:=]($a, $b)` are `$a =:= $b`. The operator form is the
            // one that sees the argument variables' containers (a call passes
            // values), so lower the call to it.
            Expr::Call { name, args, .. } if args.len() == 2 && name.as_str() == "infix:<=:=>" => {
                self.compile_expr(&Expr::Binary {
                    left: Box::new(args[0].clone()),
                    op: TokenKind::Ident("=:=".to_string()),
                    right: Box::new(args[1].clone()),
                    form: crate::ast::BinaryForm::Infix,
                });
            }
            Expr::CallOn { target, args }
                if args.len() == 2
                    && matches!(target.as_ref(), Expr::CodeVar(n) if n == "infix:<=:=>")
                    && self.lexical_infix_named("=:=").is_none() =>
            {
                self.compile_expr(&Expr::Binary {
                    left: Box::new(args[0].clone()),
                    op: TokenKind::Ident("=:=".to_string()),
                    right: Box::new(args[1].clone()),
                    form: crate::ast::BinaryForm::Infix,
                });
            }
            Expr::CallOn { target, args }
                if args.len() == 2
                    && matches!(
                        target.as_ref(),
                        Expr::CodeVar(n) if n == "infix:<=>" || n == "infix:<:=>"
                    ) =>
            {
                let opname = match target.as_ref() {
                    Expr::CodeVar(n) => n.clone(),
                    _ => unreachable!(),
                };
                let lowered =
                    Self::lower_infix_assign_call(&opname, args[0].clone(), args[1].clone());
                self.compile_expr(&lowered);
            }
            // A parameterized aggregate used as a callable is its constructor:
            // `Array[Int](1, 2)` is the same operation as
            // `Array[Int].new(1, 2)`. The parser represents the former as a
            // call-on an indexed type expression, so route it through the
            // existing typed aggregate constructor path.
            Expr::CallOn { target, args }
                if Self::is_parameterized_aggregate_type_expr(target)
                    && !args.iter().all(Self::is_callsite_line_marker)
                    && !self.sole_arg_names_a_type(args) =>
            {
                self.compile_expr(&Expr::MethodCall {
                    target: target.clone(),
                    name: Symbol::intern("new"),
                    args: args.clone(),
                    modifier: None,
                    quoted: false,
                    sugar: false,
                });
            }
            // `*<a>:k` / `*[1]:v` / `*<a>:p`: the bare `*` target makes the
            // whole adverb call a WhateverCode. Prime it around the call, as the
            // `:exists` form does around its node (#15446); the curry replaces the
            // `*`, so the inner call no longer matches this arm.
            Expr::Call { name, args, listop }
                if name.with_str(|n| n == "__mutsu_subscript_adverb")
                    && matches!(args.first(), Some(Expr::WhateverArg)) =>
            {
                self.compile_expr(&Expr::curry(Expr::Call {
                    name: *name,
                    args: args.clone(),
                    listop: *listop,
                }));
            }
            // The short-circuit compound assignment's container test
            // (`rakuast::compound::op`): one opcode, not a routine lookup.
            Expr::Call { name, args, .. }
                if name.with_str(|n| n == "__mutsu_var_has_container")
                    && let [Expr::Literal(v)] = args.as_slice()
                    && v.as_str().is_some() =>
            {
                let name_idx = self.code.add_constant(crate::value::Value::from(v.clone()));
                self.code.emit(OpCode::VarHasContainer(name_idx));
            }
            // `$x or return $y`: the statement's own op, not a routine call.
            Expr::Call { name, args, .. } if self.is_return_term(name, args) => {
                self.compile_return_term(args);
            }
            Expr::Call { name, args, .. } => {
                let eval_scope = name
                    .with_str(|n| n == "EVAL")
                    .then(|| self.note_eval_scope_names());
                // `f(@a.AT-POS($i))` hands the callee the element's container
                // exactly as `f(@a[$i])` does (List::MoreUtils `pairwise`
                // binds `is rw` parameters this way), so spell it as the
                // subscript the rw-argument machinery already understands.
                if args.iter().any(Self::is_array_at_pos_call) {
                    let args: Vec<Expr> = args.iter().map(Self::at_pos_call_as_index).collect();
                    self.compile_expr_call(name, &args);
                } else {
                    self.compile_expr_call(name, args);
                }
                if let Some(scope) = eval_scope {
                    self.mark_eval_site(scope);
                }
            }
            Expr::UserRoutineCall { name, args, .. } => {
                self.compile_expr_user_routine_call(name, args);
            }
            // `($k //= 3) = 4`, `(@a[$i++] = 3) = 4` run the first assignment,
            // then write its target.
            Expr::LvalueCall { args, .. }
                if args.first().is_some_and(|target| {
                    matches!(target.peel_parens(), Expr::CompoundAssign { .. })
                        || Self::assigns_to_element(target)
                        || Self::assigns_through_accessor(target)
                }) && let Some(source) = self.symbolic_container_source(expr) =>
            {
                self.compile_expr(&source);
            }
            Expr::LvalueCall { form, args }
                if self.assigned_eval_scope.is_none()
                    && let Some(scope) = self.note_assigned_eval(form.name(), args) =>
            {
                self.assigned_eval_scope = Some(scope);
                self.compile_expr(expr);
                if let Some(scope) = self.assigned_eval_scope.take() {
                    self.mark_eval_site(scope);
                }
            }
            Expr::LvalueCall { form, args } if self.compile_bound_element_store(*form, args) => {}
            Expr::LvalueCall { form, args } => {
                if *form == crate::lvalue_call::LvalueCallForm::AssignMethod
                    && let [invocant, method, rest @ ..] = args.as_slice()
                    && let Some(cells) = self.core_list_cells(invocant, |list| {
                        super::list_item_cells::picked_from(list, method)
                    })
                {
                    let mut args = vec![cells, method.clone()];
                    args.extend_from_slice(rest);
                    self.compile_expr_call(&Symbol::intern(form.name()), &args);
                    return;
                }
                // `$o.x = @a[0, 1]` keeps the elements' containers, as `$x = ...`.
                if *form == crate::lvalue_call::LvalueCallForm::AssignMethod
                    && let Some(value) = args.get(crate::lvalue_call::ASSIGN_METHOD_VALUE_ARG_INDEX)
                    && let Some(kept) = super::list_item_cells::stored_item(value)
                {
                    let mut args = args.clone();
                    args[crate::lvalue_call::ASSIGN_METHOD_VALUE_ARG_INDEX] = kept;
                    self.compile_expr_call(&Symbol::intern(form.name()), &args);
                    return;
                }
                self.compile_expr_call(&Symbol::intern(form.name()), args);
            }
            // A contextualizer is the `.item` / `.list` / `.hash` call rakudo
            // lowers it to; it is its own node only so `.AST` can tell it from
            // a user-written call of the same name.
            Expr::Contextualizer { kind, inner }
                if let Expr::DoBlock {
                    body,
                    label: None,
                    origin: crate::ast::DoBlockOrigin::Desugar,
                } = &**inner
                    && let Some(body) = self.declare_shared_scope(body) =>
            {
                self.compile_expr(&Expr::Contextualizer {
                    kind: *kind,
                    inner: Box::new(Expr::DoBlock {
                        body,
                        label: None,
                        origin: crate::ast::DoBlockOrigin::Desugar,
                    }),
                });
            }
            Expr::Contextualizer { kind, inner } => {
                // A `{ ... }` composer flattens its elements first, as the
                // slurpy of rakudo's composer does: `{ a => 1, () }` is
                // `{a => 1}`, where `(a => 1, ()).hash` has an odd count.
                let target = if *kind == crate::ast::ContextKind::HashComposer {
                    Box::new(Expr::MethodCall {
                        target: inner.clone(),
                        name: Symbol::intern("flat"),
                        args: Vec::new(),
                        modifier: None,
                        quoted: false,
                        sugar: false,
                    })
                } else if *kind == crate::ast::ContextKind::Item
                    && let Some(kept) = super::list_item_cells::stored_item(inner)
                {
                    // `$(@a[0, 1])` holds the elements' containers.
                    Box::new(kept)
                } else {
                    inner.clone()
                };
                self.compile_expr(&Expr::MethodCall {
                    target,
                    name: Symbol::intern(kind.method()),
                    args: Vec::new(),
                    modifier: None,
                    quoted: false,
                    sugar: kind.method() == "list",
                });
            }
            // `$lock.protect: { ... }`: the block runs in place (ADR-15530).
            Expr::MethodCall {
                target,
                name,
                args,
                modifier: None,
                quoted: false,
                ..
            } if !self.in_protect_fallback
                && self.is_value_only(expr)
                && *name == crate::sym!("protect")
                && let Some(body) = protect_region::in_place_body(args) =>
            {
                self.compile_protect_region(expr, target, &args[0], body);
            }
            // `@a.unique.map({ $_ = 9 })`: the block writes the items it is given.
            Expr::MethodCall {
                target,
                name,
                args,
                modifier: None,
                quoted: false,
                sugar,
            } if matches!(name.as_str(), "map" | "flatmap")
                && let [block] = args.as_slice()
                && super::list_item_cells::block_writes_items(block)
                && let Some(items) = self.core_list_cells(
                    target,
                    // `.map` asks a slice for its containers at run time.
                    if *name == crate::sym!("map") {
                        super::list_item_cells::chained_items
                    } else {
                        super::list_item_cells::written_items
                    },
                ) =>
            {
                self.compile_expr(&Expr::MethodCall {
                    target: Box::new(items),
                    name: *name,
                    args: args.clone(),
                    modifier: None,
                    quoted: false,
                    sugar: *sugar,
                });
            }
            // `&f.assuming($a)` holds `$a` itself (`primed_args.rs`).
            Expr::MethodCall {
                target,
                name,
                args,
                modifier,
                quoted: false,
                sugar,
            } if *name == crate::sym!("assuming")
                && let Some(primers) = self.primers_with_containers(args) =>
            {
                self.compile_expr(&Expr::MethodCall {
                    target: target.clone(),
                    name: *name,
                    args: primers,
                    modifier: *modifier,
                    quoted: false,
                    sugar: *sugar,
                });
            }
            // `.value++ for %h.sort`: the Pairs share the values' containers.
            Expr::MethodCall {
                target,
                name,
                args,
                modifier: None,
                quoted: false,
                sugar,
            } if self.unit_writes.pair_values
                && let Some(pairs) =
                    super::list_item_cells::pairs_source(target, name.as_str()) =>
            {
                self.compile_expr(&Expr::MethodCall {
                    target: Box::new(pairs),
                    name: *name,
                    args: args.clone(),
                    modifier: None,
                    quoted: false,
                    sugar: *sugar,
                });
            }
            Expr::MethodCall {
                target,
                name,
                args,
                modifier: None,
                quoted: false,
                sugar,
            } if matches!(name.as_str(), "map" | "flatmap")
                && let Some(cells) = self.core_list_cells(target, |list| {
                    super::list_item_cells::cut_lists_written_by(list, args)
                }) =>
            {
                self.compile_expr(&Expr::MethodCall {
                    target: Box::new(cells),
                    name: *name,
                    args: args.clone(),
                    modifier: None,
                    quoted: false,
                    sugar: *sugar,
                });
            }
            // `$($/)` is the container `$/`, whose default is Nil, not a new
            // one that would turn a Nil into Any.
            Expr::MethodCall { name, .. }
                if *name == crate::sym!("item")
                    && let Some(special @ Expr::Var(var)) = Self::container_behind_item(expr)
                    && matches!(var.as_str(), "/" | "!") =>
            {
                self.compile_expr(special);
                self.code.emit(OpCode::Itemize);
            }
            // `do { @a[0, 1] }.map({ $_++ })`: the slice the block answers holds
            // the elements' containers, as a slice before the dot does.
            Expr::MethodCall {
                target,
                name,
                args,
                modifier,
                quoted,
                sugar,
            } if matches!(
                target.peel_parens(),
                Expr::DoBlock { .. } | Expr::DoStmt(_) | Expr::Try { .. } | Expr::Ternary { .. }
            ) && let Some(target) = super::list_item_cells::answering_kept_slices(target) =>
            {
                self.compile_expr(&Expr::MethodCall {
                    target: Box::new(target),
                    name: *name,
                    args: args.clone(),
                    modifier: *modifier,
                    quoted: *quoted,
                    sugar: *sugar,
                });
            }
            // `(do $r).push(3)`, `($c ?? $r !! $s)<k>.push(3)`: the container
            // that answers gets an Array when it holds nothing.
            Expr::MethodCall {
                target,
                name,
                args,
                modifier,
                quoted,
                sugar,
            } if crate::compile_shared::vivifies_undefined_receiver(name.as_str())
                && let Some(target) = self
                    .hold_choice(target)
                    .or_else(|| self.hold_choice_root(target)) =>
            {
                self.compile_expr(&Expr::MethodCall {
                    target: Box::new(target),
                    name: *name,
                    args: args.clone(),
                    modifier: *modifier,
                    quoted: *quoted,
                    sugar: *sugar,
                });
            }
            // `@c.push(@a[0, 1])`: the item is the List of the elements'
            // containers.
            Expr::MethodCall {
                target,
                name,
                args,
                modifier,
                quoted,
                sugar,
            } if (*name == crate::sym!("push") || *name == crate::sym!("unshift"))
                && let Some(args) = super::list_item_cells::stored_items(args) =>
            {
                self.compile_expr(&Expr::MethodCall {
                    target: target.clone(),
                    name: *name,
                    args,
                    modifier: *modifier,
                    quoted: *quoted,
                    sugar: *sugar,
                });
            }
            // The Slip of an array holds the element containers (#23277).
            Expr::MethodCall {
                target, name, args, ..
            } if *name == crate::sym!("Slip")
                && args.is_empty()
                && matches!(target.peel_parens(), Expr::ArrayVar(_))
                && self
                    .core_list_cells(expr, super::list_item_cells::containers_source)
                    .is_some() =>
            {
                if let Some(cells) =
                    self.core_list_cells(expr, super::list_item_cells::containers_source)
                {
                    self.compile_expr(&cells);
                }
            }
            Expr::MethodCall {
                target,
                name,
                args,
                modifier,
                quoted,
                sugar,
            } if let Some(target) = pseudo_stash_store::method_receiver(target, *name) => {
                self.compile_expr(&Expr::MethodCall {
                    target: Box::new(target),
                    name: *name,
                    args: args.clone(),
                    modifier: *modifier,
                    quoted: *quoted,
                    sugar: *sugar,
                });
            }
            // `MY.WHO`, `LEXICAL.WHO`: a lexical pseudo-package's stash is the
            // pseudo-stash of this site (`MY::`), read where the pad is live.
            Expr::MethodCall {
                target,
                name,
                args,
                modifier: None,
                ..
            } if args.is_empty()
                && *name == crate::sym!("WHO")
                && matches!(target.as_ref(), Expr::BareWord(p) if matches!(p.as_str(), "MY" | "LEXICAL" | "OUTER")) =>
            {
                let Expr::BareWord(package) = target.as_ref() else {
                    unreachable!("guarded above");
                };
                self.compile_expr(&Expr::PseudoStash(format!("{package}::")));
            }
            // A MOP macro written as a plain identifier call (`$x.WHAT`) is a
            // primitive on the value, not a method call (ADR-22082 D1).
            Expr::MethodCall {
                target,
                name,
                args,
                modifier: None,
                quoted: false,
                ..
            } if args.is_empty()
                && let Some(kind) = crate::opcode::MopMacroKind::of_method(name.as_str()) =>
            {
                self.compile_expr(target);
                self.code.emit(OpCode::MopMacro(kind));
            }
            // An explicit `.list` call consumes a `Seq` (raku: `$s.list; $s.List`
            // throws `X::Seq::Consumed`), while the `@$s` / `@($s)` contextualizer
            // (parsed with `sugar: true`) re-reads one. Both reach the VM as the
            // same method name, so mark the explicit call for the VM
            // (`OpCode::ConsumeReifiedSeq`, #9930).
            Expr::MethodCall {
                target,
                name,
                args,
                modifier: None,
                quoted: false,
                sugar: false,
            } if args.is_empty() && *name == crate::sym!("list") => {
                if matches!(target.as_ref(), Expr::Var(_))
                    && !self.is_readonly_loop_param_var(target)
                {
                    self.compile_expr_method_on_var(target, name, args, &None, false, true);
                } else {
                    self.compile_expr(&Expr::MethodCall {
                        target: target.clone(),
                        name: *name,
                        args: Vec::new(),
                        modifier: None,
                        quoted: false,
                        sugar: true,
                    });
                }
                self.insert_accessor_ref_marker(OpCode::ConsumeReifiedSeq);
            }
            // `.defined` on the topic or on a `with`'s once-evaluated temp
            // (`with_desugar`: `(my $__with_tmp_N = X).defined`, and the
            // statement modifier's `given X { if .defined { S } }`). The method
            // reads its invocant and never writes the variable, so it asks the
            // value the read (or the declaration) leaves on the stack instead
            // of re-resolving the variable by name for a by-name
            // `CallMethodMut`, which took the general method path (#18208).
            Expr::MethodCall {
                target,
                name,
                args,
                modifier: None,
                quoted: false,
                sugar: false,
            } if args.is_empty()
                && *name == crate::sym!("defined")
                && super::with_defined::is_defined_probe_target(target) =>
            {
                // `CallDefined` is the `.defined` call `andthen`/`orelse`
                // make: a user `.defined` (class, role mixin, type object) is
                // dispatched, anything else answers structurally with no
                // method dispatch (#18274: ~3k instructions per `with`).
                self.compile_expr(target);
                self.code.emit(OpCode::CallDefined);
            }
            // `(EXPR).method` is exactly `EXPR.method`. Parentheses in Raku are
            // pure grouping: they never introduce a container and never strip
            // one, so a parenthesized target must reach the SAME specialised
            // dispatch arms below that a bare target does. Peel the wrapper
            // here rather than teaching each arm about `Grouped` — without it
            // `($x).VAR` fell through to the generic value-level dispatch and
            // reported the contained value's type (`Int`) where raku reports
            // the container (`Scalar`).
            Expr::MethodCall {
                target,
                name,
                args,
                modifier,
                quoted,
                sugar,
            } if matches!(target.as_ref(), Expr::Grouped(_)) => {
                let Expr::Grouped(inner) = target.as_ref() else {
                    unreachable!()
                };
                let peeled = Expr::MethodCall {
                    target: inner.clone(),
                    name: *name,
                    args: args.clone(),
                    modifier: *modifier,
                    quoted: *quoted,
                    sugar: *sugar,
                };
                self.compile_expr(&peeled);
            }
            Expr::MethodCall {
                target,
                name,
                args,
                modifier: None,
                quoted: false,
                ..
            } if *name == crate::sym!("VAR")
                && args.is_empty()
                && self.compile_var_of_choice(target) => {}
            // A type and a compile-time variable (`::?CLASS`) have no container.
            Expr::MethodCall {
                target,
                name,
                args,
                modifier: None,
                quoted: false,
                ..
            } if *name == crate::sym!("VAR")
                && args.is_empty()
                && self.is_term_without_container(target) =>
            {
                self.compile_expr(target);
                self.code
                    .emit(OpCode::MopMacro(crate::opcode::MopMacroKind::Var));
            }
            // `@a.map({ $_ })[0].VAR` is the Array element's container.
            Expr::MethodCall {
                target,
                name,
                args,
                modifier: None,
                quoted: false,
                ..
            } if *name == crate::sym!("VAR")
                && args.is_empty()
                && self
                    .core_list_cells(target, super::list_item_cells::element_of_containers)
                    .is_some() =>
            {
                self.compile_index_element(target);
                self.code
                    .emit(OpCode::MopMacro(crate::opcode::MopMacroKind::Var));
            }
            // Method call on mutable variable target (needs writeback)
            Expr::MethodCall {
                target,
                name,
                args,
                modifier,
                quoted,
                ..
            } if *name == crate::sym!("VAR")
                && args.is_empty()
                && modifier.is_none()
                && !quoted
                && self.var_on_index_takes_element_path(target.as_ref()) =>
            {
                // `.VAR` on `@a[0]` / `%h<k>` (a *named* container's element) needs
                // the element-variable metadata path. A `.VAR` on a subscript of a
                // literal (`[1,2,3][1].VAR`) has no named source, so it falls
                // through to the general method dispatch below — otherwise the
                // special path emitted no value and the next chained method
                // (`.VAR.^name`) underflowed the stack. A *slice* subscript
                // (`@a[0,1]`, `%h<a b>`, `@a[0..1]`) falls through too: raku
                // hands back a `List` of containers there and `.VAR` on a `List`
                // is identity, so the element-descriptor path would answer
                // `Scalar` where raku says `List`.
                self.compile_expr_method_var_on_index(target);
            }
            // `$m.return-rw` is the method spelling of `return-rw $m`: the
            // invocant is the location being handed back, so it takes the same
            // container-producing compile (`compile_return_rw_arg`) as the
            // listop form. Routed through the listop arm rather than method
            // dispatch, which would pass the invocant as a decontainerized
            // value (ADR-0059).
            Expr::MethodCall {
                target,
                name,
                args,
                modifier,
                quoted,
                ..
            } if *name == crate::sym!("return-rw")
                && args.is_empty()
                && modifier.is_none()
                && !quoted =>
            {
                let call = Expr::Call {
                    name: *name,
                    args: vec![(**target).clone()],
                    listop: false,
                };
                self.compile_expr(&call);
            }
            Expr::MethodCall {
                target,
                name,
                args,
                modifier,
                quoted,
                ..
            } if *name == crate::sym!("VAR")
                && args.is_empty()
                && modifier.is_none()
                && !quoted
                && matches!(target.as_ref(), Expr::MethodCall { .. }) =>
            {
                // `.VAR` on a method-call result (`$obj.attr.VAR`): flag the
                // inner dispatch so a public attribute accessor returns the
                // attribute slot's `ContainerRef` cell — `.VAR` then yields the
                // attribute's real container (for `does` mixins / `.VAR.attr =`
                // rw writes) instead of a detached value copy. A non-accessor
                // inner method ignores the flag (identity `.VAR`, as before).
                self.compile_expr(target);
                self.mark_trailing_method_call_as_accessor_ref();
                self.code
                    .emit(OpCode::MopMacro(crate::opcode::MopMacroKind::Var));
            }
            // `S.AT-KEY(k)` / `S.AT-POS(i)` on a sigilless binding: the receiver is read
            // through its raw slot so a missing element's deferred token
            // survives (`compile_expr_method_generic`, #21875). They
            // write nothing back to the binding.
            Expr::MethodCall {
                target,
                name,
                args,
                modifier: None,
                quoted,
                ..
            } if crate::sym_in!(*name, "AT-KEY" | "AT-POS")
                && args.len() == 1
                && matches!(target.as_ref(), Expr::BareWord(bare) if self.sigilless_locals.contains(bare.as_str())) =>
            {
                self.compile_expr_method_generic(target, name, args, &None, *quoted);
            }
            Expr::MethodCall {
                target,
                name,
                args,
                modifier,
                quoted,
                ..
            } if (matches!(
                target.as_ref(),
                Expr::Var(_)
                    | Expr::ArrayVar(_)
                    | Expr::HashVar(_)
                    | Expr::CodeVar(_)
                    | Expr::BareWord(_)
            ) && !self.is_readonly_loop_param_var(target))
                || matches!(name.as_str(), "values" | "pairs" | "kv")
                    && super::list_item_cells::held_scalar(target).is_some()
                || Self::is_dostmt_vardecl(target)
                || Self::assigned_scalar_name(target).is_some()
                || Self::is_any_type_literal(target) =>
            {
                self.compile_expr_method_on_var(target, name, args, modifier, *quoted, false);
            }
            // Method call on indexed target with mutating method -- needs writeback.
            Expr::MethodCall {
                target,
                name,
                args,
                modifier,
                quoted,
                ..
            } if self.is_mutating_method_on_index(target, name) => {
                self.compile_expr_method_on_index(target, name, args, modifier, *quoted);
            }
            // Compile-time fold: Nil.gist / Nil.raku / Nil.perl → "Nil"
            // Nil is also used for uninitialized variables (which are Any type objects),
            // so we can only constant-fold when the target is the *literal* Nil keyword.
            Expr::MethodCall {
                target, name, args, ..
            } if matches!(target.as_ref(), Expr::Literal(v) if v.is_nil())
                && args.is_empty()
                && matches!(name.as_str(), "gist" | "raku" | "perl") =>
            {
                let idx = self.code.add_constant(Value::str_from("Nil"));
                self.code.emit(OpCode::LoadConst(idx));
            }
            // `Nil.push` / `.append` / `.unshift` / `.prepend` on a *literal* Nil
            // is illegal in Raku ("Use of Nil.<method> not allowed"). This must be
            // distinguished from autovivification of a runtime-undefined container
            // element (`@a[5].push`) or variable (`$x.push`), which is legal -- so
            // we only reject the literal `Nil` keyword here, matching the gist/raku
            // fold above.
            Expr::MethodCall { target, name, .. }
                if matches!(target.as_ref(), Expr::Literal(v) if v.is_nil())
                    && matches!(name.as_str(), "push" | "append" | "unshift" | "prepend") =>
            {
                let msg = format!("Use of Nil.{} not allowed", name.resolve());
                let idx = self.code.add_constant(Value::str(msg));
                self.code.emit(OpCode::LoadConst(idx));
                self.code.emit(OpCode::Die {
                    user_throw: false,
                    list_arg: false,
                });
            }
            // Method call on nested-index target with mutating method — chained
            // element-for-mutation loads, no writeback (container identity §3.2).
            // e.g. %h<a><b>.push(1, 2)
            Expr::MethodCall {
                target,
                name,
                args,
                modifier,
                quoted,
                ..
            } if self.is_nested_mutating_method_on_index(target, name) => {
                self.compile_expr_nested_method_on_index(target, name, args, modifier, *quoted);
            }
            // `lazy for ITERABLE { BODY }` => MakeGather wrapping the for loop
            // so the body is not evaluated prematurely.
            Expr::MethodCall {
                target, name, args, ..
            } if name.as_str() == "lazy" && args.is_empty() && Self::is_dostmt_for(target) => {
                if let Some(gather_block) = Self::make_lazy_for_gather(target) {
                    let body = self.compile_gather_body(&gather_block, true);
                    self.code.emit(OpCode::MakeGather(
                        body,
                        crate::opcode::GatherMode::LazyLoop,
                    ));
                } else {
                    self.compile_expr_method_generic(target, name, args, &None, false);
                }
            }
            // Method call on non-variable target (no writeback needed)
            Expr::MethodCall {
                target,
                name,
                args,
                modifier,
                quoted,
                ..
            } => {
                self.compile_expr_method_generic(target, name, args, modifier, *quoted);
            }
            // `$x.&(EXPR)`, `$x.$code` and `$x.&{ ... }` call the code with
            // `$x`'s own container, as `$x.&f` calls `&f`.
            Expr::DynamicMethodCall {
                target,
                name_expr,
                args,
                modifier: None | Some('?'),
                quoted: false,
            } if Self::calls_code_on_receiver(target, name_expr) => {
                let args =
                    std::iter::once(Self::receiver_as_argument(target)).chain(args.iter().cloned());
                self.compile_expr(&Expr::CallOn {
                    target: Box::new(Self::called_code(name_expr).clone()),
                    args: args.collect(),
                });
                self.code.mark_last_op_receiver_call();
            }
            // Dynamic method call: target."$name"(args)
            Expr::DynamicMethodCall {
                target,
                name_expr,
                args,
                modifier,
                quoted,
            } => {
                self.compile_expr_dynamic_method(target, name_expr, args, modifier, *quoted);
            }
            // Hyper method call: target>>.method(args)
            Expr::HyperMethodCall {
                target,
                name,
                args,
                modifier,
                quoted,
            } => {
                self.compile_expr_hyper_method(target, name, args, modifier, *quoted);
            }
            Expr::HyperMethodCallDynamic {
                target,
                name_expr,
                args,
                modifier,
            } => {
                self.compile_expr_hyper_method_dynamic(target, name_expr, args, modifier);
            }
            // Indexing
            Expr::Index {
                target,
                index,
                is_positional,
                spelling,
            } => {
                // `::<Dir>` is `::('Dir')`.
                if matches!(target.as_ref(), Expr::PseudoStash(stash) if stash == "::") {
                    if self.emit_looked_up_type(index) {
                        return;
                    }
                    if self.names_type_over_term(index) {
                        self.compile_expr(index);
                        self.emit_indirect_type_lookup();
                        return;
                    }
                }
                let names_type = *spelling != crate::ast::IndexSpelling::DottedBareword;
                let read_to_modify = std::mem::take(&mut self.compound_element_read)
                    || Self::is_compound_index(index);
                let start = self.code.ops.len();
                self.compile_expr_index(target, index, *is_positional, names_type);
                if read_to_modify {
                    self.code.mark_element_read(start);
                }
            }
            // Multi-dimensional indexing: @a[$x;$y;$z]
            Expr::MultiDimIndex {
                target,
                dimensions,
                is_positional,
            } => {
                self.compile_expr(target);
                for dim in dimensions {
                    self.compile_expr(dim);
                }
                // In `:=` bind context, produce a shared `ContainerRef` cell for
                // the leaf so `my $s := @a[0;1]; $s = v` mutates the real array.
                if self.scalar_bind_autovivify {
                    self.code.emit(OpCode::MultiDimIndexBindRef {
                        ndims: dimensions.len() as u32,
                        is_positional: *is_positional,
                    });
                } else {
                    self.code.emit(OpCode::MultiDimIndex {
                        ndims: dimensions.len() as u32,
                        is_positional: *is_positional,
                    });
                }
            }
            // Hash hyperslice: %hash{**}:adverb
            Expr::HyperSlice { target, adverb } => {
                self.compile_expr(target);
                self.code.emit(OpCode::HyperSlice(*adverb as u8));
            }
            // Deferred heredoc interpolation
            Expr::HeredocInterpolation(_, _, Some(body)) => self.compile_expr(body),
            Expr::HeredocInterpolation(content, _, None) => {
                super::compile_inputs::mark_uncacheable("compile-time heredoc interpolation");
                match crate::parser::interpolate_heredoc_content(content) {
                    Ok(resolved) => self.compile_expr(&resolved),
                    Err(error) => self.emit_deferred_error(error.into()),
                }
            }
            // String interpolation
            Expr::StringInterpolation(parts) => {
                self.compile_expr_string_interpolation(parts);
            }
            // Postfix ++ on variable
            Expr::PostfixOp {
                op: TokenKind::PlusPlus,
                expr,
            } => {
                if !self.compile_incdec_through_ternary(expr, TokenKind::PlusPlus, true) {
                    self.compile_expr_postfix_inc(expr);
                }
            }
            // Postfix -- on variable
            Expr::PostfixOp {
                op: TokenKind::MinusMinus,
                expr,
            } => {
                if !self.compile_incdec_through_ternary(expr, TokenKind::MinusMinus, true) {
                    self.compile_expr_postfix_dec(expr);
                }
            }
            // Assignment as expression
            Expr::AssignExpr {
                name,
                expr,
                is_bind,
            } => {
                self.note_copied_list(name, *is_bind, expr);
                if *is_bind && crate::rakuast::loop_bind::is_while_arg(name) {
                    self.note_hidden_arg(name, expr);
                }
                if !*is_bind && self.compile_scope_name_store(name, expr) {
                    return;
                }
                // `($OUTER::x := $y)` stores to the binding `OUTER::` names
                // (#10676, #10827; see `Stmt::Assign`).
                let outer_target = self.outer_write_target(name, *is_bind);
                let name = outer_target.as_deref().unwrap_or(name);
                // A sigil-less bareword target arrives as a term key, which
                // is where an in-scope constant (#9962) and a sigilless
                // binding (ADR-12441) both live; a name this unit cannot see
                // is resolved by the VM. A qualified symbol (`Pkg::<x> := v`)
                // is a package store, not a term.
                let package_store = crate::term_names::term_spelling(name)
                    .filter(|spelled| crate::str_scan::has_double_colon(spelled));
                self.compile_expr_assign(package_store.unwrap_or(name), expr, *is_bind);
            }
            // Source-preserving annotation for `x += y` and friends. The
            // parser has already built the ordinary assignment expansion;
            // compile that proven execution shape and keep the annotation
            // available to the RakuAST converter.
            Expr::CompoundAssign {
                target,
                op,
                rhs,
                expanded,
                ..
            } => {
                if self.compile_compound_on_assigned(target, op, rhs) {
                    return;
                }
                if (op == ".=" && self.compile_pseudo_stash_method_assign(target, rhs))
                    || self.compile_pseudo_stash_logical_assign(target, op, rhs)
                {
                    return;
                }
                if op == ".="
                    && matches!(
                        target.as_ref(),
                        Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_)
                    )
                    && let Expr::AssignExpr { expr: call, .. } = expanded.as_ref()
                    && matches!(call.as_ref(), Expr::HyperMethodCall { .. })
                {
                    self.compile_hyper_method_assign(target, call);
                    return;
                }
                // `$.attr OP= v` is a read-modify-write through the public
                // accessor, which raku itemizes -- a non-`rw` scalar accessor
                // makes the write land in a throwaway. Mark it for the
                // `AssignExpr` this expansion is about to emit.
                self.dot_twigil_rmw_assign =
                    matches!(target.as_ref(), Expr::Var(n) if Self::is_dot_twigil_scalar(n));
                self.compound_assign_target = true;
                self.compound_element_read = matches!(target.as_ref(), Expr::Index { .. });
                let start = self.code.ops.len();
                self.compile_expr(expanded);
                let hyper_method = op == ".="
                    && matches!(expanded.as_ref(), Expr::AssignExpr { expr, .. }
                        if matches!(expr.as_ref(), Expr::HyperMethodCall { .. }));
                if hyper_method {
                    self.code.mark_hyper_method_store(start);
                } else {
                    self.code.mark_store(start, CompoundStore::Update);
                }
                self.compound_element_read = false;
                self.dot_twigil_rmw_assign = false;
                self.compound_assign_target = false;
            }
            // Capture variable ($0, $1, etc.)
            Expr::CaptureVar(name) => {
                self.compile_expr_capture_var(name);
            }
            // Code variable (&foo)
            Expr::CodeVar(name) => {
                if let Some(own) = self.my_code_var(name) {
                    self.compile_expr(&own);
                    return;
                }
                if let Some(core) = crate::symbol::Symbol::lookup(name)
                    .and_then(|name| self.core_routine_hidden_elsewhere(name))
                {
                    self.compile_expr(&core);
                    return;
                }
                if let Some(member) =
                    self.class_body_symbol(name, super::class_body_types::Written::Code)
                {
                    let name_idx = self.code.add_constant(Value::str(member));
                    self.code.emit(OpCode::GetCodeVar(name_idx));
                    return;
                }
                self.fold_lexical_sub_free_vars_for_code_var(name);
                let name_idx = self.code.add_constant(Value::str(name.clone()));
                // A `&name` local in scope here is read through ITS slot: the
                // frame may hold several same-named slots (see
                // `OpCode::GetCodeVarLocal`).
                let slot = self.code_var_slot(name);
                // `local_map` keeps the slots of blocks that are over. An
                // operator has candidates beside the slot, so the one of a
                // `my &infix:<+>` that is out of scope is not read (#25883).
                let is_over = slot.is_some()
                    && name.contains("fix:<")
                    && self.amp_binding_state(name) == AmpBinding::None;
                match slot {
                    Some(slot) if !is_over && !self.import_hides_amp(name) => {
                        self.code.emit(OpCode::GetCodeVarLocal { name_idx, slot });
                    }
                    // A bare `&` of the mainline, which has no implicit
                    // `state` declaration, is evaluated once: it holds the
                    // type object of an unset callable.
                    _ if crate::ast::anon_state::is_code(name) => {
                        self.compile_expr(&Expr::BareWord("Callable".to_string()));
                    }
                    _ => {
                        self.note_unscoped_amp_read(name);
                        self.note_lexsub_code_var(name);
                        // `&g` of a routine a block-scoped `use` bound
                        // (ADR-8751): the prefix reads its binding.
                        if let Some(chain_idx) = self.lexical_import_chain_idx(Symbol::intern(name))
                        {
                            self.code.emit(OpCode::LexImportCall { chain_idx });
                        } else {
                            self.note_site_hidden_imports(Some(name));
                            self.register_late_import_fallback(Symbol::intern(name));
                        }
                        self.code.emit(if is_over || self.hides_held_code(name) {
                            OpCode::GetCodeVarLocal {
                                name_idx,
                                slot: OpCode::NO_CODE_SLOT,
                            }
                        } else {
                            OpCode::GetCodeVar(name_idx)
                        });
                    }
                }
            }
            // Hash literal
            Expr::Hash(pairs, _) => {
                self.compile_expr_hash(pairs);
            }
            // Environment variable access (%*ENV<key>)
            Expr::EnvIndex(key) => {
                let key_idx = self.code.add_constant(Value::str(key.clone()));
                self.code.emit(OpCode::GetEnvIndex(key_idx));
            }
            // Exists check (:exists)
            Expr::Exists {
                target,
                negated,
                delete,
                arg,
                adverb,
            } => {
                // `*.<a><b>:exists` is a WhateverCode over the whole subscript
                // and its adverb; the priming scope the term planted sits
                // around the subscript only, so move it out around the adverb.
                if let Expr::WhateverCurry(inner, ..) = target.as_ref() {
                    let primed = Expr::curry(Expr::Exists {
                        target: inner.clone(),
                        negated: *negated,
                        delete: *delete,
                        arg: arg.clone(),
                        adverb: *adverb,
                    });
                    self.compile_expr(&primed);
                } else {
                    self.compile_expr_exists(target, *negated, *delete, arg, adverb);
                }
            }
            Expr::ZenSlice(inner) => {
                // Outside of :exists, a zen slice decontainerizes: `$a[]` on an
                // itemized `$a = (1,2,3)` yields the plain List (flattens in a
                // following list context); non-containers pass through as-is.
                self.compile_expr(inner);
                self.code.emit(OpCode::DeitemizeZen);
            }
            // Reduction ([+] @arr)
            Expr::Reduction { op, expr } if let Some(op) = self.lexical_meta_operator(op) => {
                self.compile_expr(&Expr::Reduction {
                    op,
                    expr: expr.clone(),
                });
            }
            Expr::Reduction { op, expr }
                if let Some(declared) =
                    crate::rakuast::function_meta::declared_around_reduction(op, expr) =>
            {
                self.compile_expr(&declared);
            }
            Expr::Reduction { op, expr } if let Some(op) = self.routine_operator_in_scope(op) => {
                self.compile_expr(&Expr::Reduction {
                    op,
                    expr: expr.clone(),
                });
            }
            Expr::Reduction { op, expr } if self.reduction_without_nameds(op, expr) => {}
            Expr::Reduction { op, expr }
                if let Some(chain) = Self::andthen_reduction_chain(op, expr) =>
            {
                self.compile_expr(&chain);
            }
            Expr::Reduction { op, expr } => {
                // For short-circuit operators with a literal argument list, compile
                // inline with short-circuit bytecode to preserve lazy evaluation semantics.
                let base_op = op.strip_prefix('\\').unwrap_or(op.as_str());
                let is_scan = op.starts_with('\\');
                // `[Z&&]` / `[Z||]` / `[Zand]` / `[Zor]` etc. reduce a list of
                // lists by left-folding the binary short-circuiting `Z` meta-op,
                // which thunks its right operand. Rewrite into a left-nested
                // MetaOp tree so the per-element thunking is preserved.
                if !is_scan
                    && let Some(zop) = base_op.strip_prefix('Z')
                    && matches!(
                        zop,
                        "and" | "&&" | "or" | "||" | "//" | "andthen" | "orelse"
                    )
                    && let Expr::ArrayLiteral(items) = expr.as_ref()
                    && items.len() >= 2
                {
                    let mut iter = items.iter();
                    let mut acc = iter.next().unwrap().clone();
                    for item in iter {
                        acc = Expr::MetaOp {
                            meta: "Z".to_string(),
                            op: zop.to_string(),
                            left: Box::new(acc),
                            right: Box::new(item.clone()),
                        };
                    }
                    self.compile_expr(&acc);
                    return;
                }
                // `[=:=]` / `[!=:=]` are chain-associative container-identity
                // reductions. The binary `=:=` operator resolves container
                // identity from the operand expressions (variable names / index
                // sources), which is lost once operands are evaluated into a
                // value list. Rewrite into a conjunction of pairwise binary
                // comparisons so identity is preserved.
                if !is_scan
                    && matches!(base_op, "=:=" | "!=:=")
                    && let Expr::ArrayLiteral(items) = expr.as_ref()
                    && items.len() >= 2
                {
                    let negate = base_op == "!=:=";
                    let mut acc: Option<Expr> = None;
                    for pair in items.windows(2) {
                        // `=:=` resolves container identity from the operand
                        // expressions; `!=:=` is parsed as `!(... =:= ...)`.
                        let mut cmp = Expr::Binary {
                            left: Box::new(pair[0].clone()),
                            op: TokenKind::Ident("=:=".to_string()),
                            right: Box::new(pair[1].clone()),
                            form: Default::default(),
                        };
                        if negate {
                            cmp = Expr::Unary {
                                op: TokenKind::Bang,
                                expr: Box::new(cmp),
                                word: false,
                            };
                        }
                        acc = Some(match acc {
                            None => cmp,
                            Some(prev) => Expr::Binary {
                                left: Box::new(prev),
                                op: TokenKind::AndAnd,
                                right: Box::new(cmp),
                                form: Default::default(),
                            },
                        });
                    }
                    // Each `=:=` / `!=:=` yields a Bool, so the &&-chain result
                    // is already a Bool (no further coercion needed).
                    let combined = acc.unwrap();
                    self.compile_expr(&combined);
                    return;
                }
                // `[Z] @ = $value` is Raku's zip reduction over the freshly
                // assigned anonymous array: the assignment is evaluated first,
                // then the reduction reads the assigned container.  Compiling
                // the nested assignment as the reduction operand instead feeds
                // the assignment's RHS directly to `Reduction`, which leaves
                // this idiom as the original DataFrame/object rather than its
                // transposed tuples.
                if !is_scan
                    && base_op == "Z"
                    && let Expr::AssignExpr {
                        name,
                        expr: rhs,
                        is_bind: false,
                    } = expr.as_ref()
                {
                    let assignment = Expr::AssignExpr {
                        name: name.clone(),
                        expr: rhs.clone(),
                        is_bind: false,
                    };
                    self.compile_expr(&assignment);
                    self.code.emit(OpCode::Pop);
                    let target = if name.starts_with('@') {
                        Expr::ArrayVar(name.trim_start_matches('@').to_string())
                    } else if name.starts_with('%') {
                        Expr::HashVar(name.trim_start_matches('%').to_string())
                    } else {
                        Expr::Var(name.clone())
                    };
                    self.compile_expr(&target);
                    let spec = ReductionSpec::lower(op.as_str());
                    self.emit_lex_import_meta(spec.base);
                    let op_idx = self.code.add_reduction_spec(spec);
                    self.code.emit(OpCode::Reduction(op_idx));
                    return;
                }
                if matches!(
                    base_op,
                    "&&" | "||"
                        | "and"
                        | "or"
                        | "//"
                        | "andthen"
                        | "orelse"
                        | "notandthen"
                        | "^^"
                        | "xor"
                ) && let Expr::ArrayLiteral(items) = expr.as_ref()
                {
                    // Only use the short-circuit path when no element might
                    // produce a Slip (which needs flattening into more args).
                    let has_slip = items.iter().any(Self::expr_may_produce_slip);
                    if !has_slip {
                        // xor/^^ always use thunk approach (both scan and non-scan)
                        // for other operators, use inline for non-scan
                        if is_scan || matches!(base_op, "^^" | "xor") {
                            self.compile_thunk_reduction(base_op, items, is_scan);
                        } else {
                            self.compile_shortcircuit_reduction(base_op, items);
                        }
                        return;
                    }
                }
                self.compile_expr(expr);
                // A `$` variable is one item of the argument list: an instance
                // of an `is Range` / `is Seq` subclass in it is NOT read as the
                // list it carries (`my $q = Q.new(1, 3); [+] $q` is 3, while
                // `[+] Q.new(1, 3)` is 6, #15322). An instance has no itemized
                // form, so the spec records where the operand came from.
                let mut spec = ReductionSpec::lower(op.as_str());
                spec.item_operand = !is_scan && Self::expr_is_scalar_var(expr);
                self.emit_lex_import_meta(spec.base);
                let op_idx = self.code.add_reduction_spec(spec);
                self.code.emit(OpCode::Reduction(op_idx));
            }
            // ADR-0048 Phase 2: a phaser-as-expression / `once {}` body does
            // not take a signature in raku, same as its statement-form
            // sibling.
            Expr::PhaserExpr { body, .. } | Expr::Once { body }
                if !crate::ast::is_blockless_prefix(expr)
                    && self.emit_block_placeholder_die(body) => {}
            // Phaser expression (INIT/CHECK/END as rvalue)
            Expr::PhaserExpr { kind, body } => {
                let entry_phaser = self.in_routine_entry_phaser;
                self.in_routine_entry_phaser |= matches!(kind, PhaserKind::Enter)
                    && self.return_is_routine()
                    && self.routine_top_stmt;
                self.compile_expr_phaser(kind, body);
                self.in_routine_entry_phaser = entry_phaser;
            }
            Expr::Once { body } => {
                self.compile_expr_once(body);
            }
            // __ROUTINE__ magic
            Expr::RoutineMagic => {
                self.code.emit(OpCode::RoutineMagic);
            }
            // __BLOCK__ magic
            Expr::BlockMagic => {
                self.code.emit(OpCode::BlockMagic);
            }
            // s///, S///, tr///, HyperOp, HyperFuncOp, MetaOp, InfixFunc
            Expr::Subst { .. }
            | Expr::NonDestructiveSubst { .. }
            | Expr::Transliterate { .. }
            | Expr::HyperOp { .. }
            | Expr::HyperFuncOp { .. }
            | Expr::MetaOp { .. }
            | Expr::InfixFunc { .. } => {
                self.compile_expr_op(expr);
            }
            // ADR-0048 Phase 2: `try {}` does not take a signature in raku.
            // Only the try's OWN main body is checked here; a nested
            // `CATCH`/`CONTROL` phaser body is checked separately inside
            // `compile_try_region` after it is extracted.
            Expr::Try { body, .. }
                if !crate::ast::is_blockless_prefix(expr)
                    && self.emit_block_placeholder_die(body) => {}
            Expr::Try { body, catch } => {
                let valued = super::sunk_tail::valued_loop(body);
                let body = valued.as_ref().unwrap_or(body);
                let top = self.enter_inner_block_if(true);
                if !self.compile_try_statement_require(body, catch) {
                    let own_topic = super::body_scans::rebinds_topic(body);
                    self.in_topic_scope_if(own_topic, |c| c.compile_try(body, catch));
                }
                self.routine_top_stmt = top;
            }
            Expr::DoBlock {
                body,
                label,
                origin,
            } => {
                // Real braces open an inner block (#20539); a desugar does not.
                let top =
                    self.enter_inner_block_if(*origin == crate::ast::DoBlockOrigin::SourceBlock);
                // A block with a `CATCH` is compiled as a `try`.
                let own_topic =
                    Self::has_catch_or_control(body) && super::body_scans::rebinds_topic(body);
                self.suppress_loop_block_state_reset |= std::mem::take(&mut self.body_is_do_block);
                self.in_topic_scope_if(own_topic, |c| {
                    c.compile_do_block_node(body, label, *origin)
                });
                self.routine_top_stmt = top;
            }
            Expr::DoStmt(stmt) if self.in_when_block && Self::catches_succeed(stmt) => {
                self.in_when_block = false;
                self.compile_expr(expr);
                self.in_when_block = true;
            }
            Expr::DoStmt(stmt) if self.compile_typed_scalar_container(stmt, true) => {}
            Expr::DoStmt(stmt) => {
                self.compile_expr_do_stmt(stmt);
            }
            // ADR-0048 Phase 2: `gather {}` does not take a signature in raku
            // (unlike the bare `{}` term/routine bodies): a `$^c` inside it
            // is `X::Placeholder::Block`.
            Expr::Gather(body)
                if !crate::ast::is_blockless_prefix(expr)
                    && self.emit_block_placeholder_die(body) => {}
            Expr::Gather(_) => {
                let lifted = crate::ast::is_blockless_prefix(expr)
                    .then(|| self.lift_thunk_state(expr))
                    .flatten();
                if let Some(Expr::Gather(body)) = lifted.as_ref().or(Some(expr)) {
                    let mut body = Self::lower_sunk_list_repeat(body);
                    // The pull runs the statements in order; a nested block
                    // runs its ENTER phasers first.
                    let enters = body.iter().any(|stmt| {
                        matches!(
                            stmt,
                            Stmt::Phaser {
                                kind: PhaserKind::Enter,
                                ..
                            }
                        )
                    });
                    if enters {
                        body = vec![Stmt::Block(body)];
                    }
                    let body = self.compile_gather_body(&body, enters);
                    self.code
                        .emit(OpCode::MakeGather(body, crate::opcode::GatherMode::Seq));
                }
            }
            // ADR-0048 Phase 2: `eager {}` does not take a signature in raku.
            // A bare `{ $^c }` operand is parsed (at parse time, before this
            // oracle ever runs) directly into `Expr::AnonSubParams` with the
            // placeholder already consumed as that closure's own parameter —
            // so this cannot be caught via `placeholder_body_kind_expr`
            // (there is no `Expr::Eager`-shaped body left to classify by the
            // time compilation reaches it). Detect the same shape here
            // instead: `inner`'s own body still literally contains the caret
            // reference, so re-deriving it with `collect_unattached_placeholders`
            // reconstructs the same signal `make_anon_sub` used at parse time.
            Expr::Eager(inner) => {
                if let Expr::AnonSubParams { body, .. } = inner.as_ref()
                    && self.emit_block_placeholder_die(body)
                {
                    return;
                }
                self.compile_expr(inner);
                self.code.emit(OpCode::Eager);
            }
            Expr::Itemize(inner) => {
                self.compile_expr(inner);
                self.keep_slice_containers(inner);
                self.code.emit(OpCode::Itemize);
            }
            Expr::DeitemizeForBind(inner) => {
                self.compile_expr(inner);
                self.code.emit(OpCode::DeitemizeForBind);
            }
            // `%h<k> := $c ?? my $ !! []`, `%h<k> := Any // $y`: each arm is
            // the bound thing and keeps its container (#18566).
            Expr::IndexBindValue(rhs) if self.compile_element_bind_choice(rhs.peel_parens()) => {}
            Expr::IndexBindValue(rhs)
                if let Some(source) = self
                    .symbolic_container_source(rhs)
                    .or_else(|| self.assigned_element_source(rhs)) =>
            {
                self.compile_expr(&Expr::IndexBindValue(Box::new(source)));
            }
            Expr::IndexBindValue(rhs) => {
                // The VM takes the bound value and its source variables; the
                // sources derive from the RHS.
                let rhs = rhs.peel_parens();
                // The element of a QuantHash or a Buf is bound as a reference.
                let raw = matches!(rhs, Expr::Index { .. }) || self.raw_list_elem_terminal;
                let saved_raw = std::mem::replace(&mut self.raw_list_elem_terminal, raw);
                self.compile_call_arg(rhs);
                self.raw_list_elem_terminal = saved_raw;
                self.emit_index_bind_sources(rhs);
                self.code.emit(OpCode::IndexBindValue);
            }
            Expr::PositionalPair(inner) => {
                self.compile_expr(inner);
                self.code.emit(OpCode::ContainerizePair);
            }
            Expr::CallOn { target, args } => {
                self.compile_expr_call_on(target, args);
            }
            Expr::AnonSub {
                body,
                is_rw,
                is_raw,
                is_block,
                doc,
            } => {
                self.pending_declarator_doc = doc.clone();
                self.compile_expr_anon_sub(body, *is_rw || *is_raw, *is_block);
            }
            Expr::AnonSubParams {
                params,
                param_defs,
                return_type,
                body,
                is_rw,
                is_raw,
                custom_traits,
                is_whatever_code,
                // `declarator` records the source spelling. It selects the
                // Block vs Routine compile path (see
                // `compile_expr_anon_sub_params`), so a placeholder block
                // `{ $^a }` is a `Block` like raku's, not an anonymous `Sub`.
                declarator,
            } => {
                self.pending_declarator_doc = custom_traits.doc_slot();
                self.compile_expr_anon_sub_params(
                    params,
                    param_defs,
                    return_type,
                    body,
                    *is_rw,
                    *is_raw,
                    custom_traits,
                    *is_whatever_code,
                    *declarator,
                    custom_traits
                        .routine_name()
                        .unwrap_or_else(crate::symbol::well_known::anon),
                    None,
                );
            }
            Expr::Lambda {
                param,
                body,
                is_whatever_code,
                param_sigilless,
            } => {
                self.compile_expr_lambda(param, body, *is_whatever_code, *param_sigilless);
            }
            Expr::IndexAssign {
                target,
                index,
                value,
                is_positional,
                spelling,
            } => {
                self.check_dynamic_target(target);
                let start = self.code.ops.len();
                let kept = (!Self::for_index_is_slice(index.peel_parens()))
                    .then(|| super::list_item_cells::stored_item(value))
                    .flatten();
                let value = kept.as_ref().unwrap_or(value);
                self.compile_expr_index_assign(target, index, value, *is_positional, *spelling);
                // A subscript held in a temporary is a compound assignment's
                // (`@a[f()] += 1`, `@a[0] .= succ`).
                if Self::is_compound_index(index) {
                    self.code.mark_store(start, CompoundStore::Update);
                } else if *spelling == crate::ast::IndexSpelling::Grouped {
                    self.code.mark_compound_store(start);
                }
            }
            // Multi-dimensional index assignment: @a[$x;$y;$z] = value
            Expr::MultiDimIndexAssign {
                target,
                dimensions,
                value,
                is_positional,
            } => {
                self.check_dynamic_target(target);
                self.compile_expr_multidim_index_assign(target, dimensions, value, *is_positional);
            }
            Expr::IndirectTypeLookup(inner) => {
                if self.emit_looked_up_type(inner) {
                    return;
                }
                self.note_eval_site_chain();
                self.compile_expr(inner);
                self.emit_indirect_name_lookup(inner);
            }
            // `::(EXPR)::A::B` looks up `EXPR ~ "::A::B"`; a trailing `::`
            // names the same package (Rakudo resolves `::($n)::` to it).
            Expr::IndirectTypeLookupTail { head, tail, .. } => {
                self.note_eval_site_chain();
                self.compile_expr(head);
                if !tail.is_empty() {
                    let tail_idx = self.code.add_constant(Value::str(tail.to_string()));
                    self.code.emit(OpCode::LoadConst(tail_idx));
                    self.code.emit(OpCode::Concat);
                }
                self.emit_indirect_name_lookup(head);
            }
            Expr::IndirectCodeLookup {
                package,
                name,
                caller,
            } => {
                self.note_eval_site_chain();
                // `&CALLER::($p)::f` looks the package up from the caller.
                if *caller {
                    let prefix = self.code.add_constant(Value::str("CALLER::".to_string()));
                    self.code.emit(OpCode::LoadConst(prefix));
                    self.compile_expr(package);
                    self.code.emit(OpCode::Concat);
                } else {
                    self.compile_expr(package);
                }
                let name_idx = self.code.add_constant(Value::str(name.clone()));
                self.code.emit(OpCode::IndirectCodeLookup(name_idx));
            }
            Expr::SymbolicDeref { sigil, expr } => {
                if self.compile_declared_symbolic_name(sigil, expr) {
                    return;
                }
                self.note_eval_site_chain();
                self.compile_expr(expr);
                let sigil_idx = self.code.add_constant(Value::str(sigil.clone()));
                let scopes_idx = self.bake_lex_scope_chain();
                if sigil == "&" {
                    self.emit_code_name_site();
                }
                self.code.emit(OpCode::SymbolicDeref {
                    sigil_idx,
                    scopes_idx,
                });
            }
            Expr::SymbolicDerefAssign { sigil, expr, value } => {
                if self.compile_symbolic_name_assign(sigil, expr, value) {
                    return;
                }
                self.compile_expr(value);
                self.compile_expr(expr);
                let sigil_idx = self.code.add_constant(Value::str(sigil.clone()));
                self.code.emit(OpCode::SymbolicDerefStore(sigil_idx));
            }
            Expr::IndirectTypeLookupAssign { expr, value } => {
                self.compile_expr(value);
                self.compile_expr(expr);
                self.code.emit(OpCode::IndirectTypeLookupStore);
            }
            Expr::IndirectSymbolBind { sigil, expr, value } => {
                // The value is a bind's (`OUR::<$x> := v` marks it the same
                // way), so the target shares the source's container.
                self.compile_expr(&Expr::IndexBindValue(value.clone()));
                self.compile_expr(expr);
                let sigil_idx = self.code.add_constant(Value::str(sigil.clone()));
                self.code.emit(OpCode::IndirectSymbolBind(sigil_idx));
            }
            Expr::ControlFlow {
                kind,
                label: _,
                value: Some(value),
                take_value,
            } => {
                use crate::ast::ControlFlowKind;
                self.compile_expr(value);
                if *take_value {
                    // A gather-lowered loop: a `Label` value raises the
                    // labelled signal here; any other value is taken as the
                    // iteration's result, then the signal ends the iteration.
                    self.code.emit(OpCode::LoopControlLabelArg(matches!(
                        kind,
                        ControlFlowKind::Last
                    )));
                    self.code.emit(OpCode::Dup);
                    self.code.emit(OpCode::TakeLoopValue);
                }
                self.code.emit(match kind {
                    ControlFlowKind::Last => OpCode::LastValue,
                    _ => OpCode::NextValue,
                });
            }
            Expr::ControlFlow {
                kind,
                label,
                value: None,
                take_value: _,
            } => {
                use crate::ast::ControlFlowKind;
                let op = match kind {
                    ControlFlowKind::Last => OpCode::Last(label.clone()),
                    ControlFlowKind::Next => OpCode::Next(label.clone()),
                    ControlFlowKind::Redo => OpCode::Redo(label.clone()),
                };
                self.code.emit(op);
            }
            // Block inlining: compile inline if no placeholders
            Expr::Block(stmts) => {
                self.compile_expr_block(stmts);
            }
            // Remaining expression forms not yet bytecode-native.
            Expr::PostfixOp { .. } => {
                self.code.emit(OpCode::LoadNil);
            }
        }
    }

    /// Returns true if the expression might produce a Slip value when evaluated.
    /// Used to detect cases where argument flattening is needed before reduction.
    pub(super) fn expr_may_produce_slip(expr: &Expr) -> bool {
        // A prefix `|EXPR` (how a reduction operand's `|` is parsed) or a
        // `slip(...)` call.
        matches!(
            expr,
            Expr::Unary {
                op: crate::token_kind::TokenKind::Pipe,
                ..
            }
        ) || matches!(expr, Expr::Call { name, .. } if name.as_str() == "slip")
    }

    /// Compile a non-scan short-circuit reduction `[op] items` inline.
    /// This ensures that elements after a short-circuit point are not evaluated.
    ///
    /// For `&&` / `and`: short-circuit on first false (like chained `&&`)
    /// For `||` / `or`: short-circuit on first truthy (like chained `||`)
    /// For `//`:        short-circuit on first defined (like chained `//`)
    fn compile_shortcircuit_reduction(&mut self, op: &str, items: &[Expr]) {
        if items.is_empty() {
            // Identity value
            match op {
                "&&" | "and" | "andthen" | "notandthen" => {
                    self.code.emit(OpCode::LoadTrue);
                }
                "//" | "orelse" => {
                    // [//] () and [orelse] () return Any (type object)
                    let any_idx = self
                        .code
                        .add_constant(Value::package(crate::symbol::wk::any()));
                    self.code.emit(OpCode::LoadConst(any_idx));
                }
                _ => {
                    self.code.emit(OpCode::LoadFalse);
                }
            }
            return;
        }
        if items.len() == 1 {
            self.compile_expr(&items[0]);
            return;
        }

        match op {
            "&&" | "and" => {
                // [&&] a, b, c, d  =>  a && b && c && d
                // If any element is false, return it and don't evaluate the rest.
                // Pattern:
                //   compile a; dup; JumpIfFalse end; pop
                //   compile b; dup; JumpIfFalse end; pop
                //   ...
                //   compile last
                //   end: (all jumps patch here)
                let mut jump_ends = Vec::new();
                let last_idx = items.len() - 1;
                for (i, item) in items.iter().enumerate() {
                    self.compile_expr(item);
                    if i < last_idx {
                        self.code.emit(OpCode::Dup);
                        let je = self.code.emit(OpCode::JumpIfFalse(0));
                        jump_ends.push(je);
                        self.code.emit(OpCode::Pop);
                    }
                }
                for je in jump_ends {
                    self.code.patch_jump(je);
                }
            }
            "||" | "or" => {
                // [||] a, b, c, d  =>  a || b || c || d
                // If any element is truthy, return it and don't evaluate the rest.
                // `JumpIfTrue` peeks, so a truthy element stays on the stack as
                // the result:
                //   compile a; JumpIfTrue done; pop
                //   compile b; JumpIfTrue done; pop
                //   ...
                //   compile last
                //   done:
                self.compile_peeking_short_circuit(items, OpCode::JumpIfTrue(0));
            }
            "//" => {
                // [//] a, b, c, d  =>  a // b // c // d
                // Return first defined value: the `||` shape with the
                // peeking `JumpIfNotNil`.
                self.compile_peeking_short_circuit(items, OpCode::JumpIfNotNil(0));
            }
            // `$_` is the element before, and a block is called with it, as
            // between the operators written out.
            "andthen" | "notandthen" | "orelse" => {
                let token = match op {
                    "andthen" => TokenKind::AndThen,
                    "notandthen" => TokenKind::NotAndThen,
                    _ => TokenKind::OrElse,
                };
                let chain = items.iter().cloned().reduce(|left, right| Expr::Binary {
                    left: Box::new(left),
                    op: token.clone(),
                    right: Box::new(right),
                    form: crate::ast::BinaryForm::Infix,
                });
                if let Some(chain) = chain {
                    self.compile_expr(&chain);
                }
            }
            _ => {
                // Fallback: compile as normal array and use Reduction opcode
                for item in items {
                    self.compile_expr(item);
                    if Self::expr_is_scalar_var(item) {
                        self.code.emit(OpCode::Itemize);
                    }
                }
                self.code.emit(OpCode::MakeArray(items.len() as u32));
                let spec = ReductionSpec::lower(op);
                self.emit_lex_import_meta(spec.base);
                let op_idx = self.code.add_reduction_spec(spec);
                self.code.emit(OpCode::Reduction(op_idx));
            }
        }
    }

    /// Compile a thunk-based short-circuit reduction.
    /// Each item is wrapped as an anonymous block (thunk), then a special
    /// lazy reduction opcode evaluates them with short-circuit semantics.
    ///
    /// `is_scan` controls whether to collect intermediate results (scan/triangle
    /// reduction `[\op]`) or just return the final result (`[op]`).
    fn compile_thunk_reduction(&mut self, op: &str, items: &[Expr], is_scan: bool) {
        if items.is_empty() && !is_scan {
            // Identity value for empty reduction
            match op {
                "^^" | "xor" => {
                    self.code.emit(OpCode::LoadFalse);
                }
                "//" | "orelse" => {
                    let any_idx = self
                        .code
                        .add_constant(Value::package(crate::symbol::wk::any()));
                    self.code.emit(OpCode::LoadConst(any_idx));
                }
                "&&" | "and" => {
                    self.code.emit(OpCode::LoadTrue);
                }
                _ => {
                    self.code.emit(OpCode::LoadFalse);
                }
            }
            return;
        }
        // Wrap each expression as an anonymous block (thunk) so the VM can
        // evaluate them lazily.
        for item in items {
            let body = vec![crate::ast::Stmt::Expr(item.clone())];
            self.compile_expr_anon_sub(&body, false, true);
        }
        self.code.emit(OpCode::MakeArray(items.len() as u32));
        // The thunked short-circuit reduction form: the spec's
        // `shortcircuit` flag (with `scan` for the triangle variant) is what
        // the old `"_sc_"` / `"\\_sc_"` string prefixes encoded.
        let op_idx = self.code.add_reduction_spec(ReductionSpec {
            scan: is_scan,
            negate: false,
            shortcircuit: true,
            reverse: false,
            item_operand: false,
            base: crate::symbol::Symbol::intern(op),
        });
        self.code.emit(OpCode::Reduction(op_idx));
    }

    /// Returns true if `expr` is `DoStmt(For { .. })`.
    fn is_dostmt_for(expr: &Expr) -> bool {
        if let Expr::DoStmt(stmt) = expr {
            matches!(stmt.as_ref(), Stmt::For { .. })
        } else {
            false
        }
    }

    /// Build a gather body for `lazy for ITERABLE { BODY }`.
    /// The result is a block wrapping a for loop that calls `take` on each value.
    fn make_lazy_for_gather(target: &Expr) -> Option<Vec<Stmt>> {
        if let Expr::DoStmt(stmt) = target
            && let Stmt::For {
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
            } = stmt.as_ref()
        {
            let gather_body = vec![Stmt::For {
                iterable: iterable.clone(),
                param: param.clone(),
                param_def: param_def.clone(),
                params: params.clone(),
                params_def: params_def.clone(),
                body: Self::wrap_loop_body_last_in_take(body),
                label: label.clone(),
                mode: *mode,
                rw_block: *rw_block,
                explicit_zero_params: *explicit_zero_params,
                is_statement_modifier: *is_statement_modifier,
                uses_block_magic: *uses_block_magic,
            }];
            return Some(gather_body);
        }
        None
    }
}
