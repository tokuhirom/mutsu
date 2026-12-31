use super::native_operand::{NativeChain, NativeOperand};
use super::*;
use crate::value::LiteralValueExt;
use crate::value::RegexLitValueExt;

impl Compiler {
    /// Compile the left side of `xx`, run in place. Raku makes a thunk of it,
    /// which is a scope that `OUTER::` counts.
    // Cost: O(n) beyond compiling `left`, n = its size.
    fn compile_xx_operand(&mut self, left: &Expr) {
        if !super::outer_ref::expr_names_outer_scope(left) {
            return self.compile_expr(left);
        }
        self.push_local_scope();
        self.compile_expr(left);
        self.pop_local_scope();
    }

    /// Emit the op a `key => value` builds its result with: `MakeNamedArg`
    /// for a bareword-keyed argument written directly in an argument list
    /// (or a colonpair, which parses to the same shape; ADR-0021 I2/I3),
    /// which keeps the named marker, else `MakePair`, which an imported
    /// `infix:<=>>` candidate may replace (ADR-8751 stage 2).
    fn emit_make_pair(&mut self, mint_named_pair: bool, readonly: bool) {
        self.emit_make_pair_lazy(mint_named_pair, readonly, false);
    }

    /// [`Self::emit_make_pair`], with `lazy` for the `:$var` argument of a
    /// `CallMethodMut` site (`OpCode::MakeNamedArg`'s `lazy`).
    fn emit_make_pair_lazy(&mut self, mint_named_pair: bool, readonly: bool, lazy: bool) {
        if mint_named_pair {
            self.code.emit(OpCode::MakeNamedArg { readonly, lazy });
        } else {
            self.emit_lex_import_builtin_op(&OpCode::MakePair);
            self.code.emit(OpCode::MakePair);
        }
    }

    /// Whether a smartmatch RHS is a plain `Regex` literal (a bare `/…/`
    /// or adverb-less `m/…/`). This is the *compile-time* half of the Slice 6.3
    /// step 2 gate that lets the smartmatch op skip its conservative post-match
    /// `env_dirty` re-sync: a plain regex match writes only `$/`/captures, never
    /// an arbitrary caller variable — UNLESS the pattern runs an embedded `{ }`
    /// code block (which the *runtime* half catches precisely via
    /// `SlotCoherence::pending_local_updates`). Excludes `RegexWithAdverbs`
    /// (`:pos`/`:g`/… carry match state across calls), named/Sub regexes,
    /// substitution, transliteration, and non-regex smartmatch — all of which
    /// keep the conservative mark.
    pub(super) fn rhs_is_plain_regex_literal(expr: &Expr) -> bool {
        match expr {
            Expr::Literal(v) => matches!(v.view(), crate::ast::LitView::Regex { adverbs: false }),
            Expr::MatchRegex(v) => v.is_plain(),
            Expr::RegexLiteral { value, .. } => value.is_plain(),
            Expr::MatchRegexTree { value, .. } => value.is_plain(),
            _ => false,
        }
    }

    /// The chain's root lvalue variable name (`x` / `@a` / `%h`), if the leftmost
    /// operand of an `andthen`/`orelse`/`notandthen` chain is a simple variable.
    // Cost: O(c), c = chain length.
    /// A `<...>` subscript written with literal words: `<w>` (one string) or
    /// `<a b>` (a list of them).
    fn is_literal_angle_key(index: &Expr) -> bool {
        let is_str = |e: &Expr| matches!(e, Expr::Literal(v) if matches!(v.view(), crate::ast::LitView::Str(_)));
        match index {
            Expr::ArrayLiteral(items) => !items.is_empty() && items.iter().all(is_str),
            other => is_str(other),
        }
    }

    pub(super) fn compile_expr_binary(
        &mut self,
        expr: &Expr,
        left: &Expr,
        op: &TokenKind,
        right: &Expr,
    ) {
        // ADR-0021 I2/I3: read-and-clear immediately, before any nested
        // compile (including of `left`/`right` below) can see it — see the
        // field doc on `mint_named_pair`.
        let mint_named_pair = self.mint_named_pair;
        self.mint_named_pair = false;
        // A lexical `&infix:<op>` (parameter or `my &infix:<op>`) shadows the
        // builtin operator: `$a op $b` calls it (#16967).
        if !self.lexical_infix_ops.is_empty()
            // `a => 1` is a pair literal, not a use of the operator.
            && !(matches!(op, TokenKind::FatArrow)
                && matches!(left, Expr::Literal(lit) if lit.as_str().is_some()))
            && let Some(name) = self.lexical_infix_callable(op)
        {
            self.note_lexical_infix_call(&name);
            self.compile_expr(&Expr::CallOn {
                target: Box::new(Expr::CodeVar(name)),
                args: vec![left.clone(), right.clone()],
            });
            return;
        }
        // Constant folding (ADR-0006 §2.1): a literal-only pure expression
        // (`60 * 60 * 24`) is evaluated here and collapses to one LoadConst.
        if let Some(folded) = self.try_const_fold_binary(left, op, right) {
            let idx = self.code.add_constant(folded);
            self.code.emit(OpCode::LoadConst(idx));
            return;
        }
        // Parser artifact: `@a[0] = "k" => 1` reaches the compiler as
        // `(IndexAssign{value:"k"}) => 1` because the element-assign RHS is
        // parsed below fat-arrow precedence. Raku's `=` is LOOSER than `=>`,
        // so re-associate: the assigned value is the whole Pair.
        if matches!(op, TokenKind::FatArrow)
            && let Expr::IndexAssign {
                target,
                index,
                value,
                is_positional,
                ..
            } = left
        {
            // Apply the same bareword auto-quote the expression parser does
            // for pair keys (`@a[0] = k => 1`).
            let key = match value.as_ref() {
                Expr::BareWord(name) if !name.contains("::") => {
                    Expr::Literal(crate::ast::Literal::str(name.clone()))
                }
                other => other.clone(),
            };
            let pair = Expr::Binary {
                left: Box::new(key),
                op: TokenKind::FatArrow,
                right: Box::new(right.clone()),
                form: Default::default(),
            };
            self.compile_expr(&Expr::IndexAssign {
                target: target.clone(),
                index: index.clone(),
                value: Box::new(pair),
                is_positional: *is_positional,
                spelling: Default::default(),
            });
            return;
        }
        // `X but R<words>` / `X does R<words>` is rakudo's spelling of
        // `X but R(<words>)`: the mixin operator reads a compile-time type
        // subscripted with a literal key as the role plus its initial value
        // (Actions' `mixin_op`), although `R<words>` alone is just `Any`.
        let role_value_right;
        let right: &Expr = if matches!(op, TokenKind::Ident(name) if name == "but" || name == "does")
            && let Expr::Index {
                target,
                index,
                is_positional: false,
                ..
            } = right
            && let Expr::BareWord(role) = target.as_ref()
            && Self::is_literal_angle_key(index)
        {
            role_value_right = Expr::Call {
                name: crate::symbol::Symbol::intern(role),
                args: vec![index.as_ref().clone()],
                listop: false,
            };
            &role_value_right
        } else {
            right
        };
        // Iteratively flatten left-recursive Binary chains for simple opcodes
        // to avoid stack overflow on deeply nested expressions like
        // "a" ~ "b" ~ "c" ~ ... (300+ operands).
        if let Some(opcode) = Self::binary_opcode(op) {
            // Check if this is a left-recursive chain of the same operator
            // that can be compiled with a simple opcode (no special handling).
            if let Expr::Binary { op: left_op, .. } = left
                && left_op == op
                && !matches!(op, TokenKind::Ident(name) if name == "does" || name == "but")
            {
                if matches!(op, TokenKind::SetDiff | TokenKind::SetSymDiff)
                    || matches!(op, TokenKind::Ident(name) if name == "∖" || name == "⊖")
                {
                    return self.compile_set_chain(op, left, right);
                }
                // Collect all operands from the left-recursive chain
                let mut operands = Vec::new();
                let mut current: &Expr = expr;
                while let Expr::Binary {
                    left: inner_left,
                    op: inner_op,
                    right: inner_right,
                    ..
                } = current
                {
                    if inner_op != op {
                        break;
                    }
                    operands.push(inner_right.as_ref());
                    current = inner_left.as_ref();
                }
                // For junction operators (|, &, ^), emit all operands then a
                // single multi-operand opcode so user-defined overrides with
                // slurpy params get called once (list-associative).
                if let Some(multi_op) = Self::junction_multi_opcode(op) {
                    let count = operands.len() + 1; // +1 for leftmost
                    self.compile_expr(current);
                    for operand in operands.into_iter().rev() {
                        self.compile_expr(operand);
                    }
                    self.code.emit(multi_op(count as u32));
                    return;
                }
                let opcode = match opcode {
                    OpCode::InfixMin { .. } => OpCode::InfixMin { chained: true },
                    OpCode::InfixMax { .. } => OpCode::InfixMax { chained: true },
                    other => other,
                };
                // `current` is the leftmost non-matching operand
                if let Some(first) = operands.last() {
                    self.expect_late_writes(&[current, first]);
                }
                let value_only = Self::reads_operand_values_only(&opcode);
                self.compile_operand(current, value_only);
                // Operands were collected right-to-left, reverse to emit
                // left-to-right
                let mut left_operand = Some(current);
                let mut native_chain = NativeChain::new(current, &|leaf| self.native_leaf(leaf));
                for operand in operands.into_iter().rev() {
                    self.compile_operand(operand, value_only);
                    // Only the first operator of the chain has a variable on
                    // its left; the others have the previous one's result.
                    if let Some(first) = left_operand {
                        self.reread_late_written_left(first, operand);
                    }
                    // The lexical-import marker (if any) comes first: the names
                    // are keyed by the index of the op itself.
                    let step = native_chain.push(op, operand, &|leaf| self.native_leaf(leaf));
                    if let Some(step) = step
                        && let Some(op) = Self::chained_native_op(&opcode, step.unsigned)
                    {
                        left_operand = None;
                        self.emit_lex_import_builtin_compound(op);
                        self.code.emit(OpCode::NativeIntArithmetic {
                            op,
                            unsigned: step.unsigned,
                        });
                        continue;
                    }
                    self.emit_lex_import_builtin_op(&opcode);
                    self.note_numeric_operands(&opcode, left_operand.take(), operand);
                    self.code.emit(opcode.clone());
                }
                return;
            }
        }
        let is_repetition = matches!(op, TokenKind::Ident(name) if name == "xx");
        let lifted = is_repetition.then(|| self.lift_thunk_state(left)).flatten();
        let left = lifted.as_ref().unwrap_or(left);
        if matches!(op, TokenKind::Ident(name) if name == "xx")
            && let Expr::Literal(n_lit) = right
            && let crate::ast::LitView::Int(n) = n_lit.view()
            && let Expr::Call { name, .. } = left
            && *name == crate::sym!("start")
        {
            let count = n.max(0) as usize;
            for _ in 0..count {
                self.compile_expr(left);
            }
            self.code.emit(OpCode::MakeArray(count as u32));
            return;
        }
        if matches!(op, TokenKind::Ident(name) if name == "xx") {
            let declared = self.declare_thunk_variables(left, true);
            let left = declared.as_ref().unwrap_or(left);
            // Raku's list repeat re-evaluates the lhs on each repetition (xx
            // thunks its left side). For a small LITERAL count, unroll the
            // re-evaluation inline in the CURRENT frame: the thunk path below
            // wraps the lhs in a closure, where an `is rw` argument's
            // writeback does not yet reach the captured outer variable
            // (HTTP::HPACK's `decode-str($packed, $idx) xx 2` advances `$idx`
            // by reference twice) — see todo/tickets/closure-rw-arg-writeback.md.
            const XX_UNROLL_MAX: i64 = 32;
            // A scalar `constant` is folded at this point just like a literal
            // count. This is especially valuable for a small fixed repeat in a
            // hot loop: compiling a synthetic thunk and dispatching it once per
            // element adds a closure boundary that the direct, in-frame unroll
            // does not need. Only `constant_value` participates, so an ordinary
            // sigilless variable remains dynamically evaluated.
            let known_repeat_count = match right {
                Expr::Literal(value) => value.as_int(),
                Expr::BareWord(name) => self.constant_value(name).and_then(Value::as_int),
                _ => None,
            };
            if Self::xx_lhs_needs_reeval(left)
                && let Some(n) = known_repeat_count
                && (0..=XX_UNROLL_MAX).contains(&n)
            {
                for _ in 0..n {
                    self.compile_xx_operand(left);
                    // Each repetition of a Seq is a List (Raku caches it).
                    self.code.emit(OpCode::SeqToList);
                }
                self.code.emit(OpCode::MakeArray(n as u32));
                // `LHS xx N` is a Seq, not the List `MakeArray` builds.
                self.code.emit(OpCode::ListToSeq);
                return;
            }
            // Raku's list repeat reevaluates call-like lhs expressions on each
            // repetition (e.g. rand/pick). Keep literal/list lhs values as-is.
            let thunk = Self::xx_lhs_needs_reeval(left)
                || (matches!(right, Expr::Whatever) && Self::xx_lhs_reads_scalar(left));
            if thunk {
                let reevaluated_lhs = if let Expr::MethodCall {
                    target,
                    name,
                    args,
                    modifier,
                    quoted,
                    ..
                } = left
                {
                    if matches!(target.as_ref(), Expr::Var(v) if v == "_") {
                        let temp_name =
                            format!("__mutsu_xx_target_{}", super::compile_session::mint());
                        self.compile_expr(target);
                        self.emit_set_named_var(&temp_name);
                        Expr::MethodCall {
                            target: Box::new(Expr::Var(temp_name)),
                            name: *name,
                            args: args.clone(),
                            modifier: *modifier,
                            quoted: *quoted,
                            sugar: false,
                        }
                    } else {
                        left.clone()
                    }
                } else {
                    left.clone()
                };
                // `xx` thunks its lhs as a bare block, not as a routine.  A
                // routine gets a fresh undefined `$_`, while a bare block
                // closes over the current topic.  The distinction matters
                // when the repeated expression reads `$_` inside another
                // deferred block, such as a closure-generated sequence.
                let thunk = Expr::AnonSub {
                    body: vec![Stmt::Expr(reevaluated_lhs)],
                    is_rw: false,
                    is_raw: false,
                    is_block: true,
                    doc: Default::default(),
                };
                self.compile_expr(&thunk);
            } else {
                self.compile_xx_operand(left);
            }
            self.compile_expr(right);
            self.reread_late_written_left(left, right);
            self.code.emit(OpCode::ListRepeat {
                fresh: !thunk && Self::xx_lhs_builds_list(left),
                thunk,
            });
            return;
        }
        // Detect `funcname |capture` pattern (listop call with capture slip)
        // Exclude names starting with uppercase -- they are likely type
        // names, and `TypeName|OtherType` should compile as a junction.
        // A left bareword that names an in-scope term -- a sigilless binding
        // (`\g` param, `my \x`) or a `constant` -- is a value, not a listop,
        // so `g | e` is the infix junction (issue #9364).
        // The slipped bareword has to be a term itself (a sigilless capture, a
        // constant): `aa | bb` over two enum values is the infix junction.
        if *op == TokenKind::Pipe
            && matches!(right, Expr::BareWord(r) if self.bareword_is_lexical_term(r))
            && let Expr::BareWord(name) = left
            && !name.starts_with(char::is_uppercase)
            && !self.bareword_is_lexical_term(name)
        {
            // Compile the slip arg (the capture variable) into a Slip value;
            // CallFunc spreads it via `arg_sources_idx` (ADR-0054: argument-list
            // interpolation is a call-site property, not inferred from the
            // runtime Slip shape). This mirrors the `|EXPR` handling in
            // `compile_expr_call_inner` -- build the same synthetic
            // `Expr::Unary { op: Pipe, .. }` so `add_arg_sources_constant`
            // marks position 0 with the `|` sentinel (`Value::TRUE`) instead of
            // leaving `arg_sources_idx: None`, which would make the spread-only
            // call op treat the whole Slip as a single argument.
            let slip_marker = Expr::Unary {
                op: TokenKind::Pipe,
                expr: Box::new(right.clone()),
                word: false,
            };
            let arg_sources_idx = self.add_arg_sources_constant(std::slice::from_ref(&slip_marker));
            self.compile_slip_operand(right);
            self.code.emit(OpCode::MakeSlip);
            let name_idx = self.code.add_constant(Value::str(name.clone()));
            self.code.emit(OpCode::CallFunc {
                name_idx,
                arity: 1,
                arg_sources_idx,
                literal_native_args: 0,
                static_arg_types: crate::opcode::StaticArgTypes::NONE,
            });
            return;
        }
        // Short-circuit operators
        match op {
            TokenKind::AndAnd | TokenKind::AndWord => {
                self.compile_expr(left);
                self.code.emit(OpCode::Dup);
                let jump_end = self.code.emit(OpCode::JumpIfFalse(0));
                self.code.emit(OpCode::Pop);
                // A bare regex in an `&&` predicate is an implicit smartmatch
                // against the current topic (`.defined && /pattern/`).
                // Loading the Regex object itself leaves `$/.` unset and is
                // observably wrong for callers that consume the match after
                // the predicate (for example `Str.first: { ... }`).
                match right {
                    Expr::Literal(value)
                        if matches!(
                            value.view(),
                            crate::ast::LitView::Regex { adverbs: false }
                        ) =>
                    {
                        self.compile_match_regex(&(value.to_value()))
                    }
                    Expr::RegexLiteral { value, .. } | Expr::MatchRegex(value) => {
                        self.compile_match_regex(&value.to_value())
                    }
                    _ => self.compile_expr(right),
                }
                self.code.patch_jump(jump_end);
                return;
            }
            TokenKind::OrOr | TokenKind::OrWord => {
                // `JumpIfTrue` peeks: a true left operand stays on the stack as
                // the result, a false one is popped before the right operand.
                self.compile_expr(left);
                let jump_end = self.code.emit(OpCode::JumpIfTrue(0));
                self.code.emit(OpCode::Pop);
                self.compile_expr(right);
                self.code.patch_jump(jump_end);
                return;
            }
            TokenKind::XorXor => {
                self.compile_xor_chain(left, right);
                return;
            }
            TokenKind::SlashSlash => {
                // `JumpIfNotNil` peeks, as `JumpIfTrue` does for `||`.
                self.compile_expr(left);
                let jump_end = self.code.emit(OpCode::JumpIfNotNil(0));
                self.code.emit(OpCode::Pop);
                self.compile_expr(right);
                self.code.patch_jump(jump_end);
                return;
            }
            TokenKind::AndThen | TokenKind::OrElse | TokenKind::NotAndThen
                if self.compile_topic_writing_andthen(left, op, right) =>
            {
                return;
            }
            TokenKind::OrElse => {
                let calls_rhs = Self::andthen_rhs_is_code_literal(right);
                self.compile_expr(left);
                self.code.emit(OpCode::SaveTopic);
                self.code.emit(OpCode::Dup);
                self.code.emit(OpCode::CallDefined);
                let jump_undef = self.code.emit(OpCode::JumpIfFalse(0));
                self.code.emit(OpCode::RestoreTopic);
                let jump_end = self.code.emit(OpCode::Jump(0));
                self.code.patch_jump(jump_undef);
                self.compile_andthen_rhs(right, calls_rhs);
                self.code.emit(OpCode::RestoreTopic);
                self.code.patch_jump(jump_end);
                return;
            }
            TokenKind::AndThen => {
                let calls_rhs = Self::andthen_rhs_is_code_literal(right);
                self.compile_expr(left);
                self.code.emit(OpCode::SaveTopic);
                self.code.emit(OpCode::Dup);
                self.code.emit(OpCode::CallDefined);
                let jump_undef = self.code.emit(OpCode::JumpIfFalse(0));
                self.compile_andthen_rhs(right, calls_rhs);
                self.code.emit(OpCode::RestoreTopic);
                let jump_end = self.code.emit(OpCode::Jump(0));
                self.code.patch_jump(jump_undef);
                self.code.emit(OpCode::Pop);
                let empty_idx = self.code.add_constant(Value::slip(vec![]));
                self.code.emit(OpCode::LoadConst(empty_idx));
                self.code.emit(OpCode::RestoreTopic);
                self.code.patch_jump(jump_end);
                return;
            }
            TokenKind::NotAndThen => {
                self.compile_notandthen_chain(left, right);
                return;
            }
            TokenKind::SmartMatch | TokenKind::BangTilde => {
                if self.compile_topic_writing_match(left, right, matches!(op, TokenKind::BangTilde))
                {
                    return;
                }
                let rhs_is_match_regex = matches!(
                    right,
                    Expr::MatchRegex(_)
                        | Expr::MatchRegexTree { .. }
                        | Expr::MatchRegexDynamicAdverbs { .. }
                );
                // Only a *destructive* `s///` / `tr///` refuses a left side that is only a value;
                // non-destructive `S///` / `TR///` return a copy
                // and never write back, so `1 ~~ TR/\#//` must not throw.
                let rhs_is_destructive = matches!(right, Expr::Subst { .. })
                    || matches!(
                        right,
                        Expr::Transliterate {
                            non_destructive: false,
                            ..
                        }
                    );
                if rhs_is_destructive && self.compile_subst_on_call_result(left, op, right) {
                    return;
                }
                if rhs_is_destructive && self.compile_subst_on_container(left, op, right) {
                    return;
                }
                // `@a[$i] ~~ s///` / `%h<k> ~~ s///`: an element LHS whose
                // container Raku's substitution writes through. Desugared here
                // into temp-local reads plus a value-change-gated element
                // writeback — no VM support needed. Restricted to a simple
                // variable target and a simple scalar index (no slices, no
                // Whatever-closures), and to a destructive RHS.
                if rhs_is_destructive
                    && let Expr::Index {
                        target,
                        index,
                        is_positional,
                        ..
                    } = left
                    && matches!(
                        target.as_ref(),
                        Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_)
                    )
                    && matches!(
                        index.as_ref(),
                        Expr::Literal(_) | Expr::Var(_) | Expr::Binary { .. }
                    )
                {
                    self.compile_smartmatch_element_lhs(
                        target,
                        index,
                        *is_positional,
                        matches!(op, TokenKind::BangTilde),
                        right,
                    );
                    return;
                }
                // §1.5: bake the scope-correct local slot for the LHS variable now,
                // while `local_map` reflects the current lexical scope, so the
                // runtime topic writeback (`$x ~~ s///`) writes the exact slot
                // instead of re-resolving the name against `code.locals` (which is
                // ambiguous once shadow slots exist). See
                // docs/archive/lexical-scope-slot-campaign.md.
                // `(my $y = $x) ~~ s///`: the declaration-assignment yields its
                // container, which the substitution rewrites. Run the declaration
                // first, then substitute on the variable itself.
                let hoisted_decl_var;
                let left = match left {
                    Expr::Grouped(inner) if rhs_is_destructive => match inner.as_ref() {
                        Expr::DoStmt(stmt) => match stmt.as_ref() {
                            Stmt::VarDecl { name, .. }
                                if !name.starts_with(['@', '%', '&'])
                                    && !name.contains(['(', '[']) =>
                            {
                                self.compile_stmt(stmt);
                                hoisted_decl_var = Expr::Var(name.clone());
                                &hoisted_decl_var
                            }
                            _ => left,
                        },
                        _ => left,
                    },
                    _ => left,
                };
                let written = if rhs_is_destructive || rhs_is_match_regex {
                    None
                } else {
                    self.late_written_match_lhs(left, right)
                };
                let left = written.as_ref().unwrap_or(left);
                let lhs = match left {
                    Expr::Var(name) if written.is_some() => {
                        Some(Box::new(crate::opcode::SmartMatchLhs::Written {
                            name: name.clone(),
                            slot: self.local_map.get(name.as_str()).copied(),
                        }))
                    }
                    Expr::Var(name) => Some(Box::new(crate::opcode::SmartMatchLhs::Var {
                        name: self.slot_spelling(name).into_owned(),
                        slot: self.local_map.get(name.as_str()).copied(),
                        implicit_topic: false,
                        match_term: false,
                        boxed_native: self.boxed_native_scalars.contains(name.as_str()),
                        native_declared: self.native_declared_type(name),
                    })),
                    // `$obj.meth ~~ s///`: an rw-accessor LHS whose returned
                    // container Raku's substitution writes through. Only a
                    // zero-arg plain method call on a variable qualifies, and
                    // only for a destructive RHS (a predicate match never
                    // writes back).
                    Expr::MethodCall {
                        target,
                        name,
                        args,
                        modifier: None,
                        ..
                    } if rhs_is_destructive && args.is_empty() => match target.as_ref() {
                        Expr::Var(obj) => Some(Box::new(crate::opcode::SmartMatchLhs::Method {
                            obj: obj.clone(),
                            obj_slot: self.local_map.get(obj.as_str()).copied(),
                            method: name.to_string(),
                        })),
                        _ => None,
                    },
                    _ => None,
                };
                let rhs_pure_regex = Self::rhs_is_plain_regex_literal(right);
                // A BARE `$_` RHS reads the ENCLOSING topic, not the LHS the
                // op is about to topicalize. See the opcode field's doc: the
                // test is on the written shape, so `($_)` is deliberately not
                // matched here — rakudo answers differently for it.
                let rhs_is_bare_topic = matches!(right, Expr::Var(n) if n == "_");
                // `$o.m ~~ s///` has already called the method.
                let returned = match left {
                    Expr::MethodCall { target, .. } if rhs_is_destructive => target
                        .var_key()
                        .and_then(|invocant| self.subst_invocants.get(&invocant).cloned()),
                    _ => None,
                };
                self.compile_expr(returned.as_ref().unwrap_or(left));
                let sm_idx = self.code.emit(OpCode::SmartMatchExpr {
                    rhs_end: 0,
                    negate: matches!(op, TokenKind::BangTilde),
                    lhs,
                    rhs_is_match_regex,
                    rhs_pure_regex,
                    rhs_is_bare_topic,
                });
                // When RHS is m/regex/, unwrap to the regex value since
                // SmartMatchExpr already handles the matching against LHS
                match right {
                    Expr::MatchRegex(v) | Expr::MatchRegexTree { value: v, .. } => {
                        self.compile_match_regex_rhs_value(&v.to_value());
                    }
                    Expr::MatchRegexDynamicAdverbs { .. } => {
                        let (value, adverbs) = super::expr_helpers::DynamicMatchAdverbs::of(right)
                            .expect("a dynamic m// match");
                        self.compile_regex_value_with_dynamic_adverbs(value, adverbs);
                    }
                    // The RHS is consumed by the match, never the value the
                    // expression yields, so it is not an escaping position
                    // (a regex literal there needs no `$_` snapshot).
                    Expr::Subst { .. } | Expr::NonDestructiveSubst { .. } => {
                        self.subst_subject = Some(self.interpolation_part_name(left));
                        self.with_escape(false, |c| c.compile_expr(right));
                    }
                    _ => self.with_escape(false, |c| c.compile_expr(right)),
                }
                self.code.patch_smart_match_rhs_end(sm_idx);
                return;
            }
            _ => {}
        }

        // Special-case: =:= (container identity), shared with `nqp::eqaddr`
        // (`container_identity.rs`).
        if matches!(op, TokenKind::Ident(name) if name == "=:=") {
            self.compile_container_identity(left, right);
            return;
        }

        // Whether the Pair's value is the container `right` names. Not when the
        // reader of the Pair copies the value (`copied_pairs`).
        // An operator call passes a native variable by its value (`7 => $int`);
        // an identifier key makes a Pair term, which refers to it.
        let passes_native = !mint_named_pair
            && !Self::is_literal_angle_key(left)
            && self.stored_native_kind(right).is_some();
        let takes_container = matches!(op, TokenKind::FatArrow)
            && !self.copied_pairs
            && (!passes_native || matches!(right, Expr::Grouped(_)));
        // `key => ($x)` is `key => $x`.
        let right = if takes_container {
            Self::ungrouped_variable(right)
        } else {
            right
        };

        // `key => $var`: capture the RHS scalar variable's container so the
        // Pair's value aliases `$var` (Raku write-through, S02:1704). Tag the
        // value with `WrapVarRef`; `MakePair` boxes the named local into a
        // shared `ContainerRef` cell. Only plain (non-`::`) scalar variables
        // are captured; literals and other expressions stay by-value.
        if takes_container
            && let Some(name) = Self::scalar_container_alias_name(right)
            && !self.is_readonly_param_operand(right)
        {
            let name = name.to_string();
            // The `:$var` argument its `CallMethodMut` site marked: the call op
            // decides whether the callee needs the variable's cell (#19384).
            // The topic `$_` is lazy too where it has no slot: the site reads
            // it by name (`vm_lazy_named_args`).
            let lazy = mint_named_pair
                && self.lazy_named_arg_value == right as *const Expr as usize
                && (self.local_map.contains_key(&name) || name == "_");
            self.compile_expr(left);
            self.compile_expr(right);
            self.emit_wrap_var_ref(&name);
            self.emit_make_pair_lazy(mint_named_pair, false, lazy);
            return;
        }

        // `key => ($var = v)` / `key => ($ = v)`: an assignment evaluates to
        // the assigned Scalar container, so the Pair's value aliases it like
        // `key => $var` (#21046). The anonymous `$` is the per-site state cell
        // the parser named, so every execution hands back the same container,
        // as in rakudo.
        if takes_container && let Some(name) = Self::scalar_assign_container_name(right) {
            let name = name.to_string();
            self.compile_expr(left);
            self.compile_expr(right);
            self.emit_wrap_var_ref(&name);
            self.emit_make_pair(mint_named_pair, false);
            return;
        }

        // `key => alias` where `alias` is a sigilless lexical (`my \alias =
        // $x`): it names the variable's container just like `$x` does, so the
        // Pair's value is tagged with the term's storage key (#16230).
        if takes_container && let Some(name) = self.sigilless_local_container_name(right) {
            self.compile_expr(left);
            self.compile_expr(right);
            self.emit_wrap_var_ref(&name);
            self.emit_make_pair(mint_named_pair, false);
            return;
        }

        // `key => my $x` (and `f :deps(my $x)`): the declaration takes a real
        // slot (`call_arg_decl_slots`), so the Pair's value is tagged with it
        // like `key => $x` is. A `|c` capture or an `is raw` parameter reaches
        // the declared variable itself (#16121), and so does a bind to the
        // pair's `.value` (`%h{.key} := .value`, Getopt::Long, #21649).
        if takes_container
            && let Some(name) = Self::method_arg_decl_slot_name(right)
            && !self.promoted_expr_decl_names.contains(&name)
        {
            self.compile_expr(left);
            self.with_call_arg_decl_slot(right, |s| s.compile_expr(right));
            self.emit_wrap_var_ref(&name);
            self.emit_make_pair(mint_named_pair, false);
            return;
        }

        // `key => my $ = v`: the Pair's value is the anonymous scalar's
        // container, so `.value = x` writes it (`anon_scalar_as_cell`).
        if takes_container && Self::is_untyped_anon_scalar_decl(right) {
            self.compile_expr(left);
            self.anon_scalar_as_cell = true;
            self.compile_expr(right);
            self.anon_scalar_as_cell = false;
            self.emit_make_pair(mint_named_pair, false);
            return;
        }

        // `key => (my $n = 3)`: the declared variable's container.
        if takes_container && let Some(name) = self.scalar_decl_container_name(right.peel_parens())
        {
            self.compile_expr(left);
            self.compile_expr(right);
            self.emit_wrap_var_ref(name);
            self.emit_make_pair(mint_named_pair, false);
            return;
        }

        // `key => ($c ?? $a !! $b)`, `key => $a // 3`, `key => $o.attr`: the
        // container of the operand chosen, or of the attribute.
        if takes_container
            && (self.is_container_choice(right)
                || self.is_symbolic_name(right)
                || matches!(right.peel_parens(), Expr::CompoundAssign { .. })
                || Self::is_accessor_shaped_source(right.peel_parens())
                || Self::assigns_to_element(right)
                || Self::assigns_through_accessor(right)
                || Self::is_block_argument(right.peel_parens()))
        {
            self.compile_expr(left);
            if !self.compile_kept_container(right) {
                self.compile_expr(right);
            }
            self.emit_make_pair(mint_named_pair, false);
            return;
        }

        // `key => @a[i]`: the Pair's value must alias the ELEMENT container, so
        // `$p.value = "x"` writes through to the array (ADR-0036 §1.3 row 10).
        // Compile the subscript in the same container-producing mode `=:=`
        // (above) and `return-rw` (`compile_return_rw_arg`) use — the element's
        // shared `ContainerRef` cell IS the pair value, so unlike the `$var`
        // case there is nothing to box with `WrapVarRef`. Landing this needed
        // the deferred array-element token first: routing every `key => @a[i]`
        // through the container-producing primitive while it still grew the
        // array eagerly would have extended the array at pair-construction
        // time for every out-of-range index.
        if takes_container && Self::is_outer_entry(right) {
            self.compile_expr(left);
            self.compile_outer_entry_cell(right);
            self.emit_make_pair(mint_named_pair, false);
            return;
        }
        if takes_container && matches!(right, Expr::Index { .. }) {
            self.compile_expr(left);
            let saved_av = self.scalar_bind_autovivify;
            let saved_term = self.bind_terminal;
            self.scalar_bind_autovivify = true;
            self.bind_terminal = true;
            self.compile_expr(right);
            self.scalar_bind_autovivify = saved_av;
            self.bind_terminal = saved_term;
            self.emit_make_pair(mint_named_pair, false);
            return;
        }
        if let Some(opcode) = Self::binary_opcode(op) {
            if matches!(op, TokenKind::Ident(name) if name == "does") {
                let var_name = match left {
                    // A sigil-less constant's binding is its term key (#9962).
                    Expr::BareWord(name) => Some(self.sigilless_storage_key(name)),
                    // `&f does R` rebinds the routine's `&f` the way `$x does R`
                    // rebinds `$x`, so a later `&f` is the mixed-in routine,
                    // attribute state included (#11459), rather than a fresh
                    // rebuild of the declared sub.
                    Expr::CodeVar(name) => Some(format!("&{name}")),
                    other => other.container_var_key(),
                };
                let is_bareword = matches!(left, Expr::BareWord(_));
                if let Some(name) = var_name {
                    self.compile_expr(left);
                    let tuple = self.compile_mixin_rhs(right, true);
                    let slot = self.local_map.get(&name).copied();
                    let name_idx = self.variable_name_constant(&name);
                    self.code.emit(OpCode::DoesVar {
                        name_idx,
                        slot,
                        is_bareword,
                        tuple,
                    });
                    // `my %h does R = init`: the initializer's store (the very
                    // next one) hands the role's `STORE` `:INITIALIZE`.
                    if matches!(
                        expr,
                        Expr::Binary {
                            form: crate::ast::BinaryForm::DoesDeclInit,
                            ..
                        }
                    ) {
                        self.code.emit(OpCode::MarkExplicitInitializerContext);
                    }
                    return;
                }
            }
            if self.try_emit_str_eq_local_const(&opcode, left, right)
                || self.try_emit_str_cmp_locals(&opcode, left, right)
            {
                return;
            }
            let superscript = matches!(
                expr,
                Expr::Binary {
                    form: crate::ast::BinaryForm::Superscript,
                    ..
                }
            );
            let native_unsigned = (!superscript)
                .then(|| self.native_int_binary_mode(left, right, &opcode))
                .flatten();
            self.expect_late_writes(&[left, right]);
            let value_only = Self::reads_operand_values_only(&opcode);
            self.compile_operand(left, value_only);
            let left_call = self.last_call_func_ip();
            // `but`/`does` with a role initializer (`X but R(v)`, `99 does
            // R(v)`); the `does`+variable path above does the same.
            let opcode = match opcode {
                OpCode::ButMixin { .. } => OpCode::ButMixin {
                    tuple: self.compile_mixin_rhs(right, false),
                },
                OpCode::Does { .. } => OpCode::Does {
                    tuple: self.compile_mixin_rhs(right, true),
                },
                other => {
                    self.compile_operand(right, value_only);
                    self.reread_late_written_left(left, right);
                    other
                }
            };
            let right_call = self.last_call_func_ip();
            if Self::reads_operand_values_only(&opcode) && native_unsigned.is_none() {
                for ip in [left_call, right_call].into_iter().flatten() {
                    self.mark_call_result_value_only(ip);
                }
            }
            // For `!=` between native int typed variables, emit a native-aware
            // opcode that replicates Rakudo's MoarVM behaviour: cross-signed
            // comparisons where the signed operand is negative return False.
            if matches!(opcode, OpCode::NumNe) {
                if let Some(native_flags) = self.native_ne_flags(left, right) {
                    self.code.emit(OpCode::NumNeNative(native_flags));
                } else {
                    self.emit_lex_import_builtin_op(&opcode);
                    self.code.emit(opcode);
                }
            } else if matches!(opcode, OpCode::MakePair) {
                self.emit_make_pair(mint_named_pair, self.is_readonly_param_operand(right));
            } else if let Some(unsigned) = native_unsigned {
                let op = match opcode {
                    OpCode::Add => crate::opcode::CompoundBaseOp::Add,
                    OpCode::Sub => crate::opcode::CompoundBaseOp::Sub,
                    OpCode::Mul => crate::opcode::CompoundBaseOp::Mul,
                    OpCode::BitShiftLeft => crate::opcode::CompoundBaseOp::BitShiftLeft,
                    OpCode::Pow => crate::opcode::CompoundBaseOp::Pow,
                    _ => unreachable!("native integer mode only applies to +, -, *, +< and **"),
                };
                self.emit_lex_import_builtin_compound(op);
                self.code.emit(OpCode::NativeIntArithmetic { op, unsigned });
            } else {
                self.emit_lex_import_builtin_op(&opcode);
                self.note_numeric_operands(&opcode, Some(left), right);
                self.note_native_division(&opcode, left, right);
                self.code.emit(opcode);
            }
        } else if let TokenKind::Ident(name) = op
            && matches!(name.as_str(), "~&" | "~|" | "~^")
        {
            self.expect_late_writes(&[left, right]);
            self.compile_expr(left);
            self.compile_expr(right);
            self.reread_late_written_left(left, right);
            self.emit_lex_import_infix(name);
            let name_idx = self.code.add_constant(Value::str(name.clone()));
            self.code.emit(OpCode::InfixFunc {
                name_idx,
                right_arity: 1,
                modifier_idx: None,
            });
        } else if let TokenKind::Ident(name) = op
            && let Some(call) = self.new_infix_call(name, left, right)
        {
            self.compile_expr(&call);
        } else {
            self.expect_late_writes(&[left, right]);
            self.compile_expr(left);
            self.compile_expr(right);
            self.reread_late_written_left(left, right);
            let op_name = super::helpers::token_kind_to_op_name(op);
            self.emit_lex_import_infix(&op_name);
            let name_idx = self.code.add_constant(Value::str(op_name));
            self.code.emit(OpCode::InfixFunc {
                name_idx,
                right_arity: 1,
                modifier_idx: None,
            });
        }
    }

    /// Check if both operands of `!=` are native-int-typed variables with
    /// different signedness.  Returns `Some(flags)` when at least one is
    /// unsigned and one is signed (bit 0 = left unsigned, bit 1 = right
    /// unsigned).  Returns `None` when native-aware comparison is not needed.
    fn native_ne_flags(&self, left: &Expr, right: &Expr) -> Option<u8> {
        let left_type = self.expr_native_int_type(left)?;
        let right_type = self.expr_native_int_type(right)?;
        let left_unsigned = left_type.starts_with('u') || left_type == "byte";
        let right_unsigned = right_type.starts_with('u') || right_type == "byte";
        // Only emit native-aware opcode when signedness differs
        if left_unsigned == right_unsigned {
            return None;
        }
        let mut flags = 0u8;
        if left_unsigned {
            flags |= 1;
        }
        if right_unsigned {
            flags |= 2;
        }
        Some(flags)
    }

    /// `@a[$i] ~~ s///` / `%h<k> ~~ s///` — a destructive substitution /
    /// transliteration against an element LHS. Raku topicalizes the element's
    /// *container*, so the modified topic must land back in the element; mutsu's
    /// indexing reads plain values, so desugar into:
    ///
    /// ```text
    /// tmp_idx  = <index>                 # index evaluated exactly once
    /// tmp_val  = <target>[tmp_idx]       # element value, also the LHS operand
    /// tmp_orig = tmp_val
    /// <SmartMatchExpr lhs=Var(tmp_val)>  # existing Var writeback updates tmp_val
    /// tmp_val === tmp_orig ?? ()         # unchanged (no match) -> no store
    ///                      !! <target>[tmp_idx] = tmp_val
    /// ```
    ///
    /// The identity gate keeps a non-matching attempt store-free (a custom
    /// ASSIGN-POS / immutable element must not observe it), matching Rakudo.
    fn compile_smartmatch_element_lhs(
        &mut self,
        target: &Expr,
        index: &Expr,
        is_positional: bool,
        negate: bool,
        right: &Expr,
    ) {
        let n = self.code.locals.len();
        let idx_name = format!("__mutsu_sm_idx_{n}");
        let idx_slot = self.alloc_fresh_local(&idx_name);
        let val_name = format!("__mutsu_sm_val_{n}");
        let val_slot = self.alloc_fresh_local(&val_name);
        let orig_name = format!("__mutsu_sm_orig_{n}");
        let orig_slot = self.alloc_fresh_local(&orig_name);

        self.compile_expr(index);
        self.code.emit(OpCode::SetLocal(idx_slot));
        self.compile_expr(&Expr::Index {
            target: Box::new(target.clone()),
            index: Box::new(Expr::Var(idx_name.clone())),
            is_positional,
            spelling: Default::default(),
        });
        self.code.emit(OpCode::Dup);
        self.code.emit(OpCode::SetLocal(orig_slot));
        self.code.emit(OpCode::Dup);
        self.code.emit(OpCode::SetLocal(val_slot));
        // Stack: [element] — the smartmatch LHS operand.
        let sm_idx = self.code.emit(OpCode::SmartMatchExpr {
            rhs_end: 0,
            negate,
            lhs: Some(Box::new(crate::opcode::SmartMatchLhs::Var {
                name: val_name.clone(),
                slot: Some(val_slot),
                implicit_topic: false,
                match_term: false,
                boxed_native: false,
                native_declared: None,
            })),
            rhs_is_match_regex: false,
            rhs_pure_regex: false,
            // This desugar only runs for a DESTRUCTIVE RHS (`s///` / `tr///`),
            // which is never a bare `$_`.
            rhs_is_bare_topic: false,
        });
        if matches!(right, Expr::Subst { .. }) {
            self.subst_subject = Some(self.interpolation_part_name(&Expr::Index {
                target: Box::new(target.clone()),
                index: Box::new(index.clone()),
                is_positional,
                spelling: Default::default(),
            }));
        }
        self.compile_expr(right);
        self.code.patch_smart_match_rhs_end(sm_idx);
        // Stack: [result]. Store back only when the topic actually changed.
        self.code.emit(OpCode::GetLocal(val_slot));
        self.code.emit(OpCode::GetLocal(orig_slot));
        self.code.emit(OpCode::StrictEq);
        let jump_skip = self.code.emit(OpCode::JumpIfTrue(0));
        self.code.emit(OpCode::Pop);
        self.compile_expr(&Expr::IndexAssign {
            target: Box::new(target.clone()),
            index: Box::new(Expr::Var(idx_name)),
            value: Box::new(Expr::Var(val_name)),
            is_positional,
            spelling: Default::default(),
        });
        self.code.emit(OpCode::Pop);
        let jump_end = self.code.emit(OpCode::Jump(0));
        self.code.patch_jump(jump_skip);
        self.code.emit(OpCode::Pop);
        self.code.patch_jump(jump_end);
    }

    /// The native type a parameter or a destructured declaration gave `name`
    /// (`for 1, 2 -> int $v`), which `$v ~~ int` reads as native. A plain
    /// `my int $x` is read boxed and has none.
    // Cost: O(1).
    pub(super) fn native_declared_type(&self, name: &str) -> Option<String> {
        if self.boxed_native_scalars.contains(name) {
            return None;
        }
        let constraint = self.local_types.get(name)?;
        let base = crate::type_smiley::strip_type_smiley(constraint);
        self.is_native_type_constraint(base)
            .then(|| base.to_string())
    }

    /// If `expr` is a variable reference with a native integer type
    /// constraint, return the type name.
    fn expr_native_int_type(&self, expr: &Expr) -> Option<String> {
        let var_name = match expr {
            Expr::Var(name) => name,
            _ => return None,
        };
        let constraint = self.local_types.get(var_name)?;
        let base = crate::type_smiley::strip_type_smiley(constraint);
        if crate::native_types::is_native_int_type(base) {
            Some(base.to_string())
        } else {
            None
        }
    }

    /// The machine signedness of an expression whose value takes part in native
    /// integer arithmetic; see [`Self::native_operand`].
    // Cost: O(n), n = operators of the expression.
    pub(super) fn native_int_operand_signedness(&self, expr: &Expr) -> Option<bool> {
        match self.native_operand(expr)? {
            NativeOperand::Variable { signed } => Some(signed),
            NativeOperand::Loose | NativeOperand::Element { .. } => None,
            _ => Some(true),
        }
    }

    /// What `expr` is as an operand of native integer arithmetic. Narrow native
    /// declarations still use the machine-width arithmetic register; their
    /// declared width is applied on storage.
    // Cost: O(n), n = operators of the expression.
    fn native_operand(&self, expr: &Expr) -> Option<NativeOperand> {
        NativeOperand::of(expr, &|leaf| self.native_leaf(leaf))
    }

    /// What an operand of a native type is that is no operator or constant.
    // Cost: O(s), s = scopes around this point, or O(n), n = operators of the
    // argument of an `abs`.
    fn native_leaf(&self, expr: &Expr) -> Option<NativeOperand> {
        let element = |type_name: &str| {
            crate::native_types::is_native_int_type(type_name).then(|| NativeOperand::Element {
                signed: crate::native_types::is_signed_native(type_name),
            })
        };
        match expr {
            Expr::Var(_) => self
                .native_variable_signedness(expr)
                .map(|signed| NativeOperand::Variable { signed }),
            Expr::Index { .. } | Expr::MultiDimIndex { .. } => {
                element(self.native_element_arg_type(expr)?)
            }
            Expr::BareWord(name) => element(self.native_term_type(name)?),
            Expr::Call { name, args, .. } => self
                .native_abs_call(*name, args)
                .map(|_| NativeOperand::Element { signed: true }),
            _ => None,
        }
    }

    /// `abs($i)` of a signed native integer, which has a candidate of its own:
    /// the machine operation.
    // Cost: O(n), n = operators of the argument; O(1) for any other routine.
    fn native_abs_call(&self, name: Symbol, args: &[Expr]) -> Option<Expr> {
        let [arg] = args else {
            return None;
        };
        if name != crate::sym!("abs")
            || matches!(
                self.native_operand(arg)?,
                NativeOperand::Variable { signed: false }
                    | NativeOperand::Element { signed: false }
                    | NativeOperand::Literal
                    | NativeOperand::Folded
            )
            || self.routine_name_taken(name, "abs")
        {
            return None;
        }
        Some(Expr::Call {
            name: crate::sym!("nqp::abs_i"),
            args: vec![arg.clone()],
            listop: false,
        })
    }

    /// The signedness of a variable or an attribute of a native integer type.
    // Cost: O(s), s = scopes around this point, for a name this frame does not
    // declare with a type.
    fn native_variable_signedness(&self, expr: &Expr) -> Option<bool> {
        let Expr::Var(name) = expr else {
            return None;
        };
        self.expr_native_int_type(expr)
            .map(|type_name| crate::native_types::is_signed_native(&type_name))
            .or_else(|| {
                self.local_types.get(name).and_then(|constraint| {
                    let base = crate::type_smiley::strip_type_smiley(constraint);
                    crate::native_types::is_native_int_type(base)
                        .then(|| crate::native_types::is_signed_native(base))
                })
            })
            .or_else(|| {
                let declared = match self.native_attributes.get(name) {
                    Some(attribute) if attribute.is_alias => return None,
                    Some(attribute) => attribute.ty.as_str(),
                    None => self.type_in_scopes_around(name)?,
                };
                crate::native_types::is_native_int_type(declared)
                    .then(|| crate::native_types::is_signed_native(declared))
            })
    }

    /// The type that the declaration of the scalar `name` gives, when a scope
    /// around this routine declares it (also further down than the routine,
    /// which is compiled at the entry of its scope).
    // Cost: O(s), s = scopes around this point.
    pub(super) fn type_in_scopes_around(&self, name: &str) -> Option<&str> {
        if self.local_types.contains_key(name)
            || self
                .local_scopes
                .iter()
                .any(|scope| scope.contains_key(name))
            // A parameter, in an expression of its signature.
            || self.detached_from_scopes && self.routine_scoped_names.contains(name)
        {
            return None;
        }
        let scope = self
            .enclosing_scopes
            .iter()
            .rev()
            .chain(self.declaring_scopes.iter().rev())
            .find(|scope| scope.declares(name))?;
        scope
            .scalar_type(name)
            .unwrap_or_else(|| scope.predeclared_type(name))
    }

    /// Select the native machine operation for the small set of arithmetic
    /// operators whose native candidates wrap (`+`, `-`, `*`, `+<`, `**`). A signed and
    /// unsigned operand must not be mixed; the generic path handles that case
    /// as boxed numeric arithmetic.
    pub(super) fn native_int_binary_mode(
        &self,
        left: &Expr,
        right: &Expr,
        opcode: &OpCode,
    ) -> Option<bool> {
        if !matches!(
            opcode,
            OpCode::Add | OpCode::Sub | OpCode::Mul | OpCode::BitShiftLeft | OpCode::Pow
        ) {
            return None;
        }
        let step = NativeOperand::step(left, right, &|leaf| self.native_leaf(leaf))?;
        // There is no `**` for `uint`: two of them go to the `int` one.
        Some(step.unsigned && !matches!(opcode, OpCode::Pow))
    }

    /// The infix that a call of its routine with native integers
    /// (`infix:<+>($i, 1)`) is, where that wraps.
    // Cost: O(n), n = operators of the arguments; O(1) for any other routine.
    pub(super) fn native_infix_call(&self, name: Symbol, args: &[Expr]) -> Option<Expr> {
        let (left, right) = match args {
            [left, right] => (left, right),
            [arg] if name == crate::sym!("prefix:<->") => {
                return (self.wraps_when_negated(arg)
                    && !self.routine_name_taken(name, name.as_str()))
                .then(|| Expr::Unary {
                    op: TokenKind::Minus,
                    expr: Box::new(arg.clone()),
                    word: false,
                });
            }
            _ => return self.native_abs_call(name, args),
        };
        let op = match name.as_str() {
            "infix:<+>" => TokenKind::Plus,
            "infix:<->" => TokenKind::Minus,
            "infix:<*>" => TokenKind::Star,
            "infix:<**>" => TokenKind::StarStar,
            _ => return None,
        };
        NativeOperand::step(left, right, &|leaf| self.native_leaf(leaf))?;
        (!self.routine_name_taken(name, name.as_str())).then(|| Expr::Binary {
            left: Box::new(left.clone()),
            op,
            right: Box::new(right.clone()),
            form: crate::ast::BinaryForm::Infix,
        })
    }

    /// Whether `-` before `operand` is the machine operation.
    // Cost: O(n), n = operators of the expression.
    fn wraps_when_negated(&self, operand: &Expr) -> bool {
        matches!(
            self.native_operand(operand),
            Some(
                NativeOperand::Variable { .. }
                    | NativeOperand::Element { .. }
                    | NativeOperand::Computed
                    | NativeOperand::Loose
            )
        )
    }

    /// Record that the `-` emitted next negates a native integer
    /// ([`CompiledCode::native_divisions`]). Two of them in a row are `Int`s.
    // Cost: O(n), n = operators of the expression.
    pub(super) fn note_native_negation(&mut self, operand: &Expr) {
        if self.wraps_when_negated(operand) {
            self.code.native_divisions.push(self.code.ops.len() as u32);
        }
    }

    /// The native form of an operator that is written several times in a row
    /// (`$a + $b + $c`); `None` when it has none.
    // Cost: O(1).
    fn chained_native_op(opcode: &OpCode, unsigned: bool) -> Option<crate::opcode::CompoundBaseOp> {
        use crate::opcode::CompoundBaseOp;
        match opcode {
            OpCode::Add => Some(CompoundBaseOp::Add),
            OpCode::Sub => Some(CompoundBaseOp::Sub),
            OpCode::Mul => Some(CompoundBaseOp::Mul),
            OpCode::Pow if !unsigned => Some(CompoundBaseOp::Pow),
            _ => None,
        }
    }

    /// Record that `opcode`, emitted next, divides a native signed integer by
    /// another ([`CompiledCode::native_divisions`]). One of the two may be a
    /// literal; a nonzero divisor needs no record.
    // Cost: O(n), n = operands of the two expressions.
    fn note_native_division(&mut self, opcode: &OpCode, left: &Expr, right: &Expr) {
        if !matches!(
            opcode,
            OpCode::IntDiv | OpCode::Mod | OpCode::DivisibleBy | OpCode::NotDivisibleBy
        ) {
            return;
        }
        let literal = |expr: &Expr| match expr.peel_parens() {
            Expr::Literal(value) | Expr::LiteralSrc(value, _) => match value.view() {
                crate::ast::LitView::Int(i) => Some(i),
                _ => None,
            },
            _ => None,
        };
        let divisor = literal(right);
        if divisor.is_some_and(|divisor| divisor != 0)
            || divisor.is_some() && literal(left).is_some()
        {
            return;
        }
        let signed = |expr: &Expr| {
            self.native_int_operand_signedness(expr) == Some(true)
                || self
                    .native_arithmetic_arg_type(expr)
                    .is_some_and(crate::native_types::is_signed_native)
                || matches!(expr.peel_parens(), Expr::Var(_))
                    && self
                        .declared_native_arg_type(expr)
                        .is_some_and(crate::native_types::is_signed_native)
        };
        if signed(left) && signed(right) {
            self.code.native_divisions.push(self.code.ops.len() as u32);
        }
    }

    /// Whether `expr` is an expression-position `my $ = ...` with no type,
    /// user trait or `state`: the anonymous scalar whose container a Pair
    /// keeps. Internal `__` markers do not count.
    // Cost: O(1).
    pub(super) fn is_untyped_anon_scalar_decl(expr: &Expr) -> bool {
        let Expr::DoStmt(stmt) = expr else {
            return false;
        };
        matches!(
            stmt.as_ref(),
            crate::ast::Stmt::VarDecl {
                anonymous: true,
                name,
                type_constraint,
                is_state: false,
                is_our: false,
                is_dynamic: false,
                custom_traits,
                where_constraint: None,
                ..
            } if !name.starts_with(['@', '%', '&'])
                && type_constraint.as_deref().is_none_or(|tc| matches!(tc, "Any" | "Mu"))
                && custom_traits.iter().all(|(t, _)| t.starts_with("__") || t == "default")
        )
    }
}
