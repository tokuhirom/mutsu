use super::*;
use crate::value::RegexLitValueExt;
use crate::value::StmtConstantExt;
use crate::value::ValueView;

impl Compiler {
    pub(super) fn atomic_target_name(expr: &Expr) -> Option<String> {
        match expr {
            Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_) | Expr::CodeVar(_) => {
                expr.var_key()
            }
            Expr::Index { target, index, .. }
                if matches!(target.as_ref(), Expr::PseudoStash(_)) =>
            {
                let Expr::Literal(lit) = index.as_ref() else {
                    return None;
                };
                let crate::ast::LitView::Str(raw) = lit.view() else {
                    return None;
                };
                let mut name = raw.to_string();
                if let Some(first) = name.chars().next()
                    && matches!(first, '$' | '@' | '%' | '&')
                {
                    name = name.chars().skip(1).collect();
                }
                if name.is_empty() { None } else { Some(name) }
            }
            _ => None,
        }
    }

    /// Record that `var_name` reaches an atomic-op builtin (`⚛$x`, `$x ⚛= v`,
    /// `cas($x, …)`) as the target variable, so the `compute_needs_env_sync`
    /// fold keeps its env mirror current (the builtin resolves the target by name
    /// from env). No-op for a name that is not one of this frame's own locals
    /// (an ancestor lexical / global / attribute is resolved differently). Needed
    /// because the (B) per-store env-write otherwise skips the mirror for a plain
    /// lexical, leaving the builtin to read the decl-seed placeholder.
    pub(super) fn note_atomic_env_sync_target(&mut self, var_name: &str, counts_as_write: bool) {
        // The name is recorded whether or not this code declares it: a closure
        // that bumps a CAPTURED `atomicint` has no slot for it, and the free-var
        // analysis needs the name to count the bump as a write (see
        // `CompiledCode::atomic_target_syms`).
        if counts_as_write {
            self.code
                .atomic_target_syms
                .insert(crate::symbol::Symbol::intern(var_name));
        }
        // Recorded unconditionally (even for a non-write rw-arg sink like the
        // general `cas` path): a nested closure that RMWs this name through
        // `cas` still needs it kept env/name-lane-visible, without being
        // folded into `free`/`free_writes` (that would change capture/cell
        // classification — see `CompiledCode::rw_arg_env_sync_syms`).
        self.code
            .rw_arg_env_sync_syms
            .insert(crate::symbol::Symbol::intern(var_name));
        if let Some(&slot) = self.local_map.get(var_name)
            && !self.code.atomic_env_sync_locals.contains(&slot)
        {
            self.code.atomic_env_sync_locals.push(slot);
        }
    }

    /// True if `name` is a plain env-named scalar suitable for fused
    /// compound-assignment (`$x OP= rhs`). Excludes twigil/attribute/special
    /// forms and package-qualified names; bare `$_` (name `_`) is allowed.
    fn is_plain_compound_target(name: &str) -> bool {
        match name.chars().next() {
            None => false,
            Some(first) => {
                !matches!(first, '.' | '!' | '~' | '?' | '&' | '*' | '^' | ':')
                    && !name.contains("::")
            }
        }
    }

    /// If `expr` is the `$local ~= rhs` shape, compile the RHS and emit a fused
    /// [`OpCode::ConcatAssignLocal`], which performs the whole statement —
    /// including the store — and leaves nothing on the stack; returns `true`.
    ///
    /// This is the compiler half of #8695. The unfused form reads the
    /// accumulated string onto the stack *before* the RHS runs, so the buffer
    /// is always held twice and every append has to build a fresh string:
    /// O(n²) to accumulate n characters. Emitting the read as part of a single
    /// post-RHS instruction is what lets the append own the buffer and grow it.
    ///
    /// Both the METAOP_ASSIGN spelling (`~=`, which the parser wraps in
    /// `MetaAssignIdentity::EmptyStr`) and the literal `$s = $s ~ rhs` are
    /// fused (#9141). The wrapper is what makes an undefined LHS seed `''`
    /// instead of warning, so the opcode's flag records which of the two the
    /// general path has to reproduce. `check_read_only` is the target's
    /// `CheckReadOnly` name constant, emitted after the RHS.
    pub(super) fn try_compile_fused_concat_assign_local(
        &mut self,
        name: &str,
        expr: &Expr,
        check_read_only: Option<(u32, bool)>,
    ) -> bool {
        // A private scalar attribute (`$!buf`, slot `!buf`) fuses too, inside a
        // method (where `self` is a direct local and `compile_expr_var` reads
        // the attribute through a lazily allocated slot): its in-place path
        // moves the string out of both the slot and `self`'s attribute cell
        // (#9209), and its general path is the unfused sequence.
        let private_attr = name.len() > 1
            && name.starts_with('!')
            && !name.contains("::")
            && self.local_map.contains_key("self");
        // A sigilless alias is not a container: its store suppresses
        // itemization through `MarkParamRawBindContext`, which this op does
        // not emit.
        if name.starts_with(crate::term_names::TERM_PREFIX)
            || !(Self::is_plain_compound_target(name) || private_attr)
            || !(self.local_map.contains_key(name) || private_attr)
        {
            return false;
        }
        let Expr::Binary {
            left, op, right, ..
        } = expr
        else {
            return false;
        };
        if !matches!(op, TokenKind::Tilde) {
            return false;
        }
        // `$s ~= rhs` arrives with its read wrapped in the METAOP_ASSIGN
        // identity; the literal `$s = $s ~ rhs` (#9141) without it. Both fuse,
        // and the flag keeps the general path's undefined-LHS behaviour apart.
        let (left, seed) = match left.as_ref() {
            Expr::Unary {
                op: TokenKind::MetaAssignIdentity(crate::token_kind::MetaAssignIdentity::EmptyStr),
                expr: left,
                ..
            } => (left.as_ref(), true),
            other => (other, false),
        };
        let Expr::Var(left_name) = left else {
            return false;
        };
        if left_name != name {
            return false;
        }
        let slot = self.alloc_local(name);
        // The RHS compiles exactly as the unfused `Binary` path compiles it (a
        // call-arg compile would itemize / escape-box a scalar operand).
        self.compile_expr(right);
        // After the RHS, as for the unfused assignment.
        if let Some((name_idx, modifies)) = check_read_only {
            let check = self.read_only_check_op(name_idx, modifies);
            self.code.emit(check);
        }
        self.emit_lex_import_builtin_op(&OpCode::Concat);
        self.code.emit(OpCode::ConcatAssignLocal(slot, seed));
        true
    }

    /// Whether `name` is a sigilless term of a scope outside this chunk. Its
    /// `SigillessAggregateStore` makes the read-only check too: the chunk can
    /// have a term of that name in a nested scope, which a check by name would
    /// find instead (#25644).
    // Cost: O(1).
    pub(super) fn names_free_term(&self, name: &str) -> bool {
        name.starts_with('\\') && !self.local_map.contains_key(name)
    }

    /// The read-only check of an assignment to the name at `name_idx`:
    /// `CheckReadOnlyModify` for a read-modify-write (#18986). That of a
    /// constant is refused as a plain assignment is.
    // Cost: O(1).
    pub(super) fn read_only_check_op(&self, name_idx: u32, modifies: bool) -> OpCode {
        let name = self.code.constants.get(name_idx as usize);
        let constant = matches!(name.map(Value::view), Some(ValueView::Str(name))
            if self.unit_constants.contains(name.as_str()));
        if modifies && !constant {
            OpCode::CheckReadOnlyModify(name_idx)
        } else {
            OpCode::CheckReadOnly(name_idx)
        }
    }

    /// If `expr` is `Var(name) OP rhs` with a fusable base operator and `name`
    /// is a plain env-named scalar (not a local slot), compile the rhs and emit
    /// a fused `OpCode::AtomicCompoundVar`, leaving the new value on the stack;
    /// returns `true`. This gives `$x OP= rhs` (parsed as `$x = $x OP rhs`)
    /// cross-thread-atomic read-modify-write semantics on a shared `ContainerRef`
    /// cell (Track C), mirroring the slice-1 `++`/`--` path. Local slots and a
    /// literal `$x = $x + y` are deliberately NOT fused: own locals are ~never
    /// shared cells, and fusing them regressed a hot 3M-iter loop.
    /// `check_read_only` is the target's `CheckReadOnly` name constant, emitted
    /// after the RHS as for the unfused assignment.
    pub(super) fn try_compile_fused_compound_assign(
        &mut self,
        name: &str,
        expr: &Expr,
        check_read_only: Option<(u32, bool)>,
    ) -> bool {
        let is_native = self
            .native_int_operand_signedness(&Expr::Var(name.to_string()))
            .is_some();
        if self.local_map.contains_key(name)
            || is_native && self.local_types.contains_key(name)
            || !Self::is_plain_compound_target(name)
        {
            return false;
        }
        let Expr::Binary {
            left, op, right, ..
        } = expr
        else {
            return false;
        };
        // `$x OP= rhs` wraps its LHS in the METAOP_ASSIGN identity seed; carry it
        // into the fused op so the fused and unfused forms agree on an undefined
        // container. A literal `$x = $x OP rhs` has no wrapper and no seed.
        let (left, identity) = match left.as_ref() {
            Expr::Unary {
                op: TokenKind::MetaAssignIdentity(identity),
                expr,
                ..
            } => (expr.as_ref(), Some(*identity)),
            other => (other, None),
        };
        let Expr::Var(left_name) = left else {
            return false;
        };
        if left_name != name {
            return false;
        }
        let Some(base_op) = Self::binary_opcode(op) else {
            return false;
        };
        let native = is_native
            .then(|| self.native_int_binary_mode(left, right, &base_op))
            .flatten();
        let Some(compound_op) = crate::opcode::CompoundBaseOp::from_opcode(&base_op) else {
            return false;
        };
        // Compile the rhs as a plain expression (matching the `Binary` path the
        // unfused `$x = $x OP rhs` would take); a call-arg compile can itemize /
        // escape-box the operand, which is wrong for a scalar binary operand.
        self.compile_expr(right);
        // `AtomicCompoundVar` checks a term of an enclosing scope itself.
        if let Some((check_idx, modifies)) = check_read_only.filter(|_| !self.names_free_term(name))
        {
            let check = self.read_only_check_op(check_idx, modifies);
            self.code.emit(check);
        }
        let name_idx = self.variable_name_constant(name);
        self.emit_lex_import_builtin_compound(compound_op);
        self.code.emit(OpCode::AtomicCompoundVar {
            name_idx,
            op: compound_op,
            identity,
            fatal: self.fatalize_active(),
            native,
        });
        true
    }

    pub(super) fn binary_opcode(op: &TokenKind) -> Option<OpCode> {
        match op {
            TokenKind::Plus => Some(OpCode::Add),
            TokenKind::Minus => Some(OpCode::Sub),
            TokenKind::Star => Some(OpCode::Mul),
            TokenKind::Slash => Some(OpCode::Div),
            TokenKind::Percent => Some(OpCode::Mod),
            TokenKind::StarStar => Some(OpCode::Pow),
            TokenKind::Tilde => Some(OpCode::Concat),
            TokenKind::EqEq => Some(OpCode::NumEq),
            TokenKind::BangEq => Some(OpCode::NumNe),
            TokenKind::Lt => Some(OpCode::NumLt),
            TokenKind::Lte => Some(OpCode::NumLe),
            TokenKind::Gt => Some(OpCode::NumGt),
            TokenKind::Gte => Some(OpCode::NumGe),
            TokenKind::Ident(name) if name == "eq" => Some(OpCode::StrEq),
            TokenKind::Ident(name) if name == "ne" => Some(OpCode::StrNe),
            TokenKind::Ident(name) if name == "lt" => Some(OpCode::StrLt),
            TokenKind::Ident(name) if name == "gt" => Some(OpCode::StrGt),
            TokenKind::Ident(name) if name == "before" => Some(OpCode::Before),
            TokenKind::Ident(name) if name == "after" => Some(OpCode::After),
            TokenKind::Ident(name) if name == "le" => Some(OpCode::StrLe),
            TokenKind::Ident(name) if name == "ge" => Some(OpCode::StrGe),
            TokenKind::DotDot => Some(OpCode::MakeRange),
            TokenKind::DotDotCaret => Some(OpCode::MakeRangeExcl),
            TokenKind::CaretDotDot => Some(OpCode::MakeRangeExclStart),
            TokenKind::CaretDotDotCaret => Some(OpCode::MakeRangeExclBoth),
            // Three-way comparison
            TokenKind::LtEqGt => Some(OpCode::Spaceship),
            TokenKind::Ident(name) if name == "cmp" => Some(OpCode::Cmp),
            TokenKind::Ident(name) if name == "coll" => Some(OpCode::Coll),
            TokenKind::Ident(name) if name == "unicmp" => Some(OpCode::Unicmp),
            TokenKind::Ident(name) if name == "leg" => Some(OpCode::Leg),
            // Identity/value equality
            TokenKind::EqEqEq => Some(OpCode::StrictEq),
            TokenKind::BangEqEqEq => Some(OpCode::StrictNe),
            TokenKind::Ident(name) if name == "eqv" => Some(OpCode::Eqv),
            TokenKind::Ident(name) if name == "=~=" => Some(OpCode::ApproxEq),
            // =:= is handled as a special case in compile_expr (needs containerisation flags)
            TokenKind::Ident(name) if name == "=:=" => None,
            // Divisibility
            TokenKind::PercentPercent => Some(OpCode::DivisibleBy),
            TokenKind::BangPercentPercent => Some(OpCode::NotDivisibleBy),
            // Keyword math
            TokenKind::Ident(name) if name == "div" => Some(OpCode::IntDiv),
            TokenKind::Ident(name) if name == "mod" => Some(OpCode::IntMod),
            TokenKind::Ident(name) if name == "gcd" => Some(OpCode::Gcd),
            TokenKind::Ident(name) if name == "lcm" => Some(OpCode::Lcm),
            TokenKind::Ident(name) if name == "min" => Some(OpCode::InfixMin { chained: false }),
            TokenKind::Ident(name) if name == "max" => Some(OpCode::InfixMax { chained: false }),
            // Repetition
            TokenKind::Ident(name) if name == "x" => Some(OpCode::StringRepeat),
            TokenKind::Ident(name) if name == "but" => Some(OpCode::ButMixin { tuple: false }),
            TokenKind::Ident(name) if name == "isa" => Some(OpCode::Isa),
            TokenKind::Ident(name) if name == "does" => Some(OpCode::Does { tuple: false }),
            TokenKind::Ident(name) if name == "xx" => Some(OpCode::ListRepeat {
                fresh: false,
                thunk: false,
            }),
            TokenKind::Ident(name) if name == "o" => Some(OpCode::FunctionCompose),
            // Pair
            TokenKind::FatArrow => Some(OpCode::MakePair),
            // Bitwise
            TokenKind::BitAnd => Some(OpCode::BitAnd),
            TokenKind::BitOr => Some(OpCode::BitOr),
            TokenKind::Ident(name) if name == "?|" => Some(OpCode::BoolBitOr),
            TokenKind::Ident(name) if name == "?&" => Some(OpCode::BoolBitAnd),
            TokenKind::Ident(name) if name == "?^" => Some(OpCode::BoolBitXor),
            TokenKind::BoolBitOr => Some(OpCode::BoolBitOr),
            TokenKind::BoolBitAnd => Some(OpCode::BoolBitAnd),
            TokenKind::BoolBitXor => Some(OpCode::BoolBitXor),
            TokenKind::BitXor => Some(OpCode::BitXor),
            TokenKind::BitShiftLeft => Some(OpCode::BitShiftLeft),
            TokenKind::BitShiftRight => Some(OpCode::BitShiftRight),
            TokenKind::StrBitAnd => Some(OpCode::StrBitAnd),
            TokenKind::StrBitOr => Some(OpCode::StrBitOr),
            TokenKind::StrBitXor => Some(OpCode::StrBitXor),
            TokenKind::StrShiftLeft => Some(OpCode::StrShiftLeft),
            TokenKind::StrShiftRight => Some(OpCode::StrShiftRight),
            // Set operations
            TokenKind::SetElem => Some(OpCode::SetElem),
            TokenKind::SetCont => Some(OpCode::SetCont),
            TokenKind::SetUnion => Some(OpCode::SetUnion(false)),
            TokenKind::Ident(name) if name == "∪" => Some(OpCode::SetUnion(true)),
            TokenKind::SetAddition => Some(OpCode::SetAddition(false)),
            TokenKind::Ident(name) if name == "⊎" => Some(OpCode::SetAddition(true)),
            TokenKind::SetIntersect => Some(OpCode::SetIntersect(false)),
            TokenKind::Ident(name) if name == "∩" => Some(OpCode::SetIntersect(true)),
            TokenKind::SetMultiply => Some(OpCode::SetMultiply(false)),
            TokenKind::Ident(name) if name == "⊍" => Some(OpCode::SetMultiply(true)),
            TokenKind::SetDiff => Some(OpCode::SetDiff(false)),
            TokenKind::Ident(name) if name == "∖" => Some(OpCode::SetDiff(true)),
            TokenKind::SetSymDiff => Some(OpCode::SetSymDiff(false)),
            TokenKind::Ident(name) if name == "⊖" => Some(OpCode::SetSymDiff(true)),
            TokenKind::SetSubset => Some(OpCode::SetSubset),
            TokenKind::SetSuperset => Some(OpCode::SetSuperset),
            TokenKind::SetStrictSubset => Some(OpCode::SetStrictSubset),
            TokenKind::SetStrictSuperset => Some(OpCode::SetStrictSuperset),
            TokenKind::Pipe => Some(OpCode::JunctionAny),
            TokenKind::Ampersand => Some(OpCode::JunctionAll),
            TokenKind::Caret => Some(OpCode::JunctionOne),
            TokenKind::DotDotDot => Some(OpCode::Sequence { exclude_end: false }),
            TokenKind::DotDotDotCaret => Some(OpCode::Sequence { exclude_end: true }),
            _ => None,
        }
    }

    /// Returns a constructor for multi-operand junction opcodes when the
    /// token is a junction operator (|, &, ^). Used to emit a single opcode
    /// for flattened chains so that user-defined overrides are called once
    /// with all operands (list-associative behavior).
    pub(super) fn junction_multi_opcode(op: &TokenKind) -> Option<fn(u32) -> OpCode> {
        match op {
            TokenKind::Pipe => Some(OpCode::JunctionAnyN),
            TokenKind::Ampersand => Some(OpCode::JunctionAllN),
            TokenKind::Caret => Some(OpCode::JunctionOneN),
            _ => None,
        }
    }

    /// True when the expression is a `$`-sigiled scalar variable access.
    /// `Expr::Var` represents `$` variables (the sigil is stripped).
    /// Sigilless variables appear as `Expr::BareWord` instead.
    pub(super) fn expr_is_scalar_var(expr: &Expr) -> bool {
        matches!(expr, Expr::Var(_))
    }

    /// Returns `true` when `expr` provably produces a fresh container
    /// -- i.e. the result is a copy that cannot share identity with any
    /// existing container.
    /// Try to resolve the variable name that an expression's container refers to.
    /// For `Var("foo")`, returns `Some("foo")`.
    /// For `($foo, "x")[0]` where index 0 points to `Var("foo")`, returns `Some("foo")`.
    /// For `($foo, "x", 17)[0,1][0]` (chained indexing), resolves recursively.
    // ast-walkers: allow -- a spine: follows the one operand whose container the value is
    pub(super) fn resolve_container_var_name(expr: &Expr) -> Option<String> {
        // Every shape below is asked of what the source wrote inside any
        // parentheses: `($foo, "x", 17)[0, 1][0]` names `$foo`'s container.
        match expr.peel_parens() {
            Expr::Var(name) => Some(name.clone()),
            Expr::Index {
                target,
                index,
                is_positional: true,
                ..
            } => {
                // If target is an ArrayLiteral and index is a literal Int,
                // resolve the element at that index.
                if let Expr::ArrayLiteral(elements) = target.peel_parens() {
                    if let Expr::Literal(lit) = index.peel_parens()
                        && let crate::ast::LitView::Int(i) = lit.view()
                    {
                        let i = i as usize;
                        if i < elements.len() {
                            return Self::resolve_container_var_name(&elements[i]);
                        }
                    }
                    // Multi-index slice: [0,1] produces ArrayLiteral
                    if let Expr::ArrayLiteral(indices) = index.peel_parens() {
                        // This creates a new list, not a single container.
                        // However, indexing this list with [0] later may resolve.
                        // We don't handle this case directly.
                        let _ = indices;
                    }
                }
                // If target is itself an Index (chained), try to resolve the
                // intermediate result. E.g., ($foo, "x", 17)[0,1][0]
                // The inner [0,1] produces a list, and [0] of that list is ($foo).
                // This requires knowing the inner result, which we can approximate:
                // if the inner target is an ArrayLiteral and inner index is an
                // ArrayLiteral of ints, we can compute the resulting list.
                if let Expr::Index {
                    target: inner_target,
                    index: inner_index,
                    is_positional: true,
                    ..
                } = target.peel_parens()
                    && let Expr::ArrayLiteral(elements) = inner_target.peel_parens()
                    && let Expr::ArrayLiteral(indices) = inner_index.peel_parens()
                    && let Expr::Literal(outer_lit) = index.peel_parens()
                    && let crate::ast::LitView::Int(outer_i) = outer_lit.view()
                {
                    let outer_i = outer_i as usize;
                    if outer_i < indices.len()
                        && let Expr::Literal(inner_lit) = &indices[outer_i]
                        && let crate::ast::LitView::Int(inner_i) = inner_lit.view()
                    {
                        let inner_i = inner_i as usize;
                        if inner_i < elements.len() {
                            return Self::resolve_container_var_name(&elements[inner_i]);
                        }
                    }
                }
                None
            }
            _ => None,
        }
    }

    /// If `expr` is a Var with a known local slot, return the slot index.
    /// Used by `=:=` to emit GetLocalRaw for container identity checks.
    pub(super) fn container_eq_var_slot(&self, expr: &Expr) -> Option<u32> {
        match expr.peel_parens() {
            Expr::Var(name) => self.local_map.get(name.as_str()).copied(),
            // An `@`/`%` variable is the Array/Hash itself, never a Scalar
            // container: it is `=:=` to an element only when that element was
            // `:=`-bound to it (`@d[0] := @c`), which the raw compare sees as
            // the shared cell. Comparing values instead would call an element
            // that merely holds the same Array (`@b := @a[0]`) identical.
            Expr::ArrayVar(name) => self.local_map.get(format!("@{name}").as_str()).copied(),
            Expr::HashVar(name) => self.local_map.get(format!("%{name}").as_str()).copied(),
            // The container of the variable `&c`, as `$x`'s.
            Expr::CodeVar(name) => self.local_map.get(format!("&{name}").as_str()).copied(),
            Expr::BareWord(name) if self.sigilless_locals.contains(name) => self
                .local_map
                .get(crate::term_names::term_key(name).as_str())
                .copied(),
            _ => None,
        }
    }

    /// True for a `.self` call — the one method in the raw-invocant family
    /// (`.self`, `.item`, `.snitch`) that *decontainerizes*. Rakudo's `.item`
    /// hands the invocant's container back (`$a.item =:= $a` is True) while
    /// `.self` hands back the value it holds (`$a.self =:= $a` is False), so
    /// only `.self` belongs here. A chain (`$a.self.self`) matches at the top,
    /// which is all `=:=` needs.
    pub(super) fn expr_is_self_decontainerizing(expr: &Expr) -> bool {
        matches!(
            expr,
            Expr::MethodCall {
                name, args, modifier: None, ..
            } if name.as_str() == "self" && args.is_empty()
        )
    }

    fn is_pseudo_package_value_name(name: &str) -> bool {
        matches!(name, "?CLASS" | "?ROLE" | "?PACKAGE" | "?MODULE")
    }

    /// Whether `expr` yields a bare value that can never be a Scalar
    /// container: a `.self` call, a literal, or a bareword naming a type
    /// object or term (`IterationEnd`, `Any`) rather than an in-scope
    /// sigilless variable or constant, which reads a lexical.
    pub(super) fn expr_is_decontainerized_value(&self, expr: &Expr) -> bool {
        match expr.peel_parens() {
            Expr::Literal(_) => true,
            // `::?CLASS` and its peers are pseudo-package values, even though
            // the parser represents them as `Var` for frame-anchored reads.
            Expr::Var(name) if Self::is_pseudo_package_value_name(name) => true,
            // A sigilless binding (ADR-12441) is a variable, not a bare term.
            Expr::BareWord(name) => {
                !self.local_map.contains_key(name.as_str()) && !self.names_sigilless_binding(name)
            }
            // A method call's result is an rvalue (`$tv.Int` is not `$tv`'s
            // Scalar), and `try` hands its body's value through untouched.
            // Only a statically-named call is ruled by the raw-invocant
            // family; a run-time name (`."$name"()`) is a plain call.
            Expr::DynamicMethodCall { modifier: None, .. } => true,
            Expr::Try { body, catch: None } => matches!(
                body.as_slice(),
                [Stmt::Expr(inner)]
                    if matches!(inner.peel_parens(), Expr::DynamicMethodCall { modifier: None, .. })
                        || Self::expr_is_self_decontainerizing(inner.peel_parens())
            ),
            e => Self::expr_is_self_decontainerizing(e),
        }
    }

    /// The name `=:=` asks the VM about when its other operand is a bare
    /// value: a `$` variable, or a sigilless local (`\val`), whose binding
    /// either owns a Scalar or is the value itself.
    pub(super) fn container_eq_decont_name(&self, expr: &Expr) -> Option<String> {
        match expr.peel_parens() {
            Expr::Var(name) if Self::is_pseudo_package_value_name(name) => None,
            // A sigilless binding is named by its term key (ADR-12441), which
            // is also what tells the VM it is one.
            Expr::BareWord(name)
                if self.names_sigilless_binding(name)
                    || self
                        .local_map
                        .contains_key(crate::term_names::term_key(name).as_str()) =>
            {
                Some(crate::term_names::term_key(name))
            }
            e => Self::resolve_container_var_name(e),
        }
    }

    /// Whether the left operand of `xx` must be re-evaluated on each repetition.
    /// Raku's `LHS xx N` evaluates `LHS` afresh N times. mutsu re-evaluates a
    /// known set of non-deterministic / side-effecting calls (so `rand xx 3`
    /// yields three values and `@a.push(0) xx 2` pushes twice); plain values and
    /// pure calls are replicated once. (A fully general re-evaluation is blocked
    /// by the thunk-result capture path discarding a value-returning user sub's
    /// result in sink context — tracked separately.)
    /// Raku's `xx` THUNKS its left side: the expression is re-evaluated for
    /// every repetition (`rand xx 10` is ten different numbers, and
    /// `decode-str($packed, $idx) xx 2` advances the rw offset twice —
    /// HTTP::HPACK's literal-header reader). Only a provably pure value
    /// expression may skip the thunk and repeat its value — a whitelist of
    /// "known side-effecting calls" is exactly the incomplete static analysis
    /// AGENTS.md warns about (any user sub call has to re-run).
    /// Whether evaluating an `xx` left side again would build another list: a
    /// comma list that holds anything but literals (`(@a, 2)`).
    // Cost: O(n), n = items of the list.
    pub(super) fn xx_lhs_builds_list(expr: &Expr) -> bool {
        matches!(expr.peel_parens(), Expr::ArrayLiteral(items)
            if !items.iter().all(|item| matches!(item.peel_parens(), Expr::Literal(_))))
    }

    pub(super) fn xx_lhs_needs_reeval(expr: &Expr) -> bool {
        !Self::xx_lhs_is_pure_value(expr)
    }

    /// True when repeating the VALUE is indistinguishable from re-evaluating
    /// the expression: literals and plain variable reads, plus groupings,
    /// operator combinations and list/pair composites of those. Anything
    /// call-like, block-like, or mutating falls out to the thunk path.
    // Cost: O(n), n = size of `expr`'s subtree.
    pub(super) fn xx_lhs_is_pure_value(expr: &Expr) -> bool {
        struct PureValueScan {
            pure: bool,
        }
        impl<'ast> crate::ast_visit::Visit<'ast> for PureValueScan {
            fn visit_expr(&mut self, expr: &'ast Expr) {
                if !self.pure {
                    return;
                }
                match expr {
                    Expr::Literal(_)
                    | Expr::Var(_)
                    | Expr::ArrayVar(_)
                    | Expr::HashVar(_)
                    | Expr::BareWord(_)
                    | Expr::Whatever => {}
                    // An operator over pure operands repeats its value too —
                    // this also keeps a placeholder lhs (`$^n + 1 xx $^n + 1`,
                    // constant within one call of the enclosing block) OUT of
                    // the thunk path, where wrapping it in a synthetic block
                    // would steal the placeholder from the enclosing block's
                    // signature.
                    Expr::Grouped(_)
                    | Expr::ArrayLiteral(_)
                    | Expr::PositionalPair(_)
                    | Expr::Binary { .. } => crate::ast_visit::walk_expr(self, expr),
                    // A non-mutating prefix over a pure operand (`|()`, `-$n`)
                    // — roast's `(|() xx *)[^5]` relies on the value-repeat
                    // path's Slip handling. Increment/decrement mutate and
                    // must re-evaluate.
                    Expr::Unary { op, .. }
                        if !matches!(op, TokenKind::PlusPlus | TokenKind::MinusMinus) =>
                    {
                        crate::ast_visit::walk_expr(self, expr)
                    }
                    _ => self.pure = false,
                }
            }
        }
        let mut scan = PureValueScan { pure: true };
        crate::ast_visit::Visit::visit_expr(&mut scan, expr);
        scan.pure
    }

    /// Whether the left side of an endless `xx *` reads a named scalar, whose
    /// value each repetition reads when it is pulled. The topic and placeholders
    /// belong to the block around the `xx`, which a thunk would hide.
    // Cost: O(n), n = size of `expr`'s subtree.
    pub(super) fn xx_lhs_reads_scalar(expr: &Expr) -> bool {
        #[derive(Default)]
        struct ScalarScan {
            reads: bool,
            block_bound: bool,
        }
        impl<'ast> crate::ast_visit::Visit<'ast> for ScalarScan {
            fn visit_expr(&mut self, expr: &'ast Expr) {
                if let Expr::Var(name) | Expr::ArrayVar(name) | Expr::HashVar(name) = expr {
                    if name == "_" || name.starts_with(['^', ':']) {
                        self.block_bound = true;
                    } else if matches!(expr, Expr::Var(_)) {
                        self.reads = true;
                    }
                }
                crate::ast_visit::walk_expr(self, expr);
            }
        }
        let mut scan = ScalarScan::default();
        crate::ast_visit::Visit::visit_expr(&mut scan, expr);
        scan.reads && !scan.block_bound
    }

    /// `a (-) b (-) c` and `a (^) b (^) c`: one call of the operator with all
    /// the operands, which is what a reduction of them is. The other set
    /// operators are associative, so their chains stay pairs.
    // Cost: O(n), n = operands of the chain, plus compiling each once.
    pub(super) fn compile_set_chain(&mut self, op: &TokenKind, left: &Expr, right: &Expr) {
        let mut operands = left.flatten_binary_chain(op);
        operands.push(right);
        self.compile_expr(&Expr::Reduction {
            op: mutsu_syntax::op_names::token_kind_to_op_name(op),
            expr: Box::new(Expr::ArrayLiteral(operands.into_iter().cloned().collect())),
        });
    }

    pub(super) fn compile_xor_chain(&mut self, left: &Expr, right: &Expr) {
        let mut terms = left.flatten_binary_chain(&TokenKind::XorXor);
        terms.extend(right.flatten_binary_chain(&TokenKind::XorXor));
        if terms.len() == 2 {
            self.compile_expr(terms[0]);
            self.compile_expr(terms[1]);
            self.code.emit(OpCode::XorXor);
            return;
        }

        self.tmp_counter += 1;
        let acc_slot = self.alloc_local(&format!("__mutsu_xor_acc_{}", self.tmp_counter));
        self.tmp_counter += 1;
        let seen_slot = self.alloc_local(&format!("__mutsu_xor_seen_{}", self.tmp_counter));

        self.compile_expr(terms[0]);
        self.code.emit(OpCode::Dup);
        self.code.emit(OpCode::SetLocal(acc_slot));
        let first_truthy = self.code.emit(OpCode::JumpIfTrue(0));
        self.code.emit(OpCode::LoadFalse);
        let first_done = self.code.emit(OpCode::Jump(0));
        self.code.patch_jump(first_truthy);
        self.code.emit(OpCode::LoadTrue);
        self.code.patch_jump(first_done);
        self.code.emit(OpCode::SetLocal(seen_slot));
        self.code.emit(OpCode::Pop);

        let mut early_end_jumps = Vec::new();
        for term in terms.iter().skip(1) {
            self.compile_expr(term);

            self.code.emit(OpCode::GetLocal(seen_slot));
            let seen_false = self.code.emit(OpCode::JumpIfFalse(0));

            self.code.emit(OpCode::Dup);
            let second_truthy = self.code.emit(OpCode::JumpIfTrue(0));
            self.code.emit(OpCode::Pop);
            self.code.emit(OpCode::Pop);
            let next_after_seen_true = self.code.emit(OpCode::Jump(0));

            self.code.patch_jump(second_truthy);
            self.code.emit(OpCode::Pop);
            self.code.emit(OpCode::Pop);
            self.code.emit(OpCode::LoadNil);
            self.code.emit(OpCode::Dup);
            self.code.emit(OpCode::SetLocal(acc_slot));
            self.code.emit(OpCode::LoadTrue);
            self.code.emit(OpCode::SetLocal(seen_slot));
            early_end_jumps.push(self.code.emit(OpCode::Jump(0)));

            self.code.patch_jump(seen_false);

            self.code.emit(OpCode::Dup);
            let became_truthy = self.code.emit(OpCode::JumpIfTrue(0));
            self.code.emit(OpCode::Dup);
            self.code.emit(OpCode::SetLocal(acc_slot));
            self.code.emit(OpCode::Pop);
            self.code.emit(OpCode::Pop); // consume the remaining term_value from Dup above
            let next_after_seen_false = self.code.emit(OpCode::Jump(0));

            self.code.patch_jump(became_truthy);
            self.code.emit(OpCode::SetLocal(acc_slot));
            self.code.emit(OpCode::LoadTrue);
            self.code.emit(OpCode::SetLocal(seen_slot));
            self.code.emit(OpCode::Pop);

            self.code.patch_jump(next_after_seen_true);
            self.code.patch_jump(next_after_seen_false);
        }

        for jump in early_end_jumps {
            self.code.patch_jump(jump);
        }
        self.code.emit(OpCode::GetLocal(acc_slot));
    }

    /// Load `self` for a `$.attr` accessor: emit `GetLocal` when `self` is a
    /// direct local (method body), otherwise `GetSelfOrNoSelf` which resolves
    /// `self` from the captured environment and raises X::Syntax::NoSelf
    /// (carrying the accessor's display name) when it is unavailable.
    pub(super) fn emit_load_self_for_accessor(&mut self, var_display: &str) {
        if let Some(&slot) = self.local_map.get("self") {
            self.code.emit(OpCode::GetLocal(slot));
        } else {
            let name_idx = self.code.add_constant(Value::str(var_display.to_string()));
            self.code.emit(OpCode::GetSelfOrNoSelf(name_idx));
        }
    }

    /// Compile Expr::Var -- variable access with all special cases.
    /// The placeholder parameter a bare `$x` names, if any: a block that
    /// declares `$^x` makes a later bare `$x` that same parameter, stored
    /// under `^x`, not a same-named lexical of the caller.
    pub(super) fn placeholder_name_for(&self, name: &str) -> Option<String> {
        if name.starts_with('^') || self.local_map.contains_key(name) {
            return None;
        }
        let caret = format!("^{name}");
        (self.local_map.contains_key(&caret) || self.prebound_placeholder_params.contains(&caret))
            .then_some(caret)
    }

    pub(super) fn compile_expr_var(&mut self, name: &str) {
        if self.emit_my_stash_read("$", name) {
            return;
        }
        if let Some(entry) = super::pseudo_stash_store::lexical_variable_as_subscript(name) {
            self.compile_expr(&entry);
            return;
        }
        if let Some(plain) = self.lexical_read_name(name) {
            let plain = plain.to_string();
            self.compile_expr_var(&plain);
            return;
        }
        // `$0`, `$1`, ... are `$/[0]`, `$/[1]`, ...: when this block declares
        // its own `$/` (a `-> $/ { }` / `method m($/)` parameter, `my $/`, a
        // substitution thunk's match), read the capture through it rather
        // than the env entry published by whichever match ran last.
        if !name.is_empty()
            && name.bytes().all(|b| b.is_ascii_digit())
            && self.local_map.contains_key("/")
            && let Ok(n) = name.parse::<i64>()
        {
            self.compile_expr(&Expr::Index {
                target: Box::new(Expr::Var("/".to_string())),
                index: Box::new(Expr::Literal(crate::ast::Literal::int(n))),
                is_positional: true,
                spelling: Default::default(),
            });
            return;
        }
        // ADR-0061: the reserved `$self` lexical key names the enclosing
        // routine's `$self` parameter when its signature declares one.
        // A later bare `$x` in a block that declares `$^x` names that same
        // placeholder parameter, not a same-named lexical of the caller. When
        // an interpreter-path carrier (`.map`/`.grep`/`...` callback, `where`
        // block) recompiles the body, the parameter is already bound in env
        // under `^x` (`prebound_placeholder_params`) and a by-name `x` would
        // find the caller's instead.
        if let Some(caret) = self.placeholder_name_for(name) {
            self.compile_expr_var(&caret);
            return;
        }
        // $.attr (public twigil) — compile as self.attr() method call.
        // In Raku, $.attr is syntactic sugar for self.attr(), not a variable lookup.
        if let Some(attr_name) = name.strip_prefix('.')
            && !attr_name.is_empty()
        {
            // Load self (or raise X::Syntax::NoSelf when unavailable, e.g. in
            // the mainline or a bare statement in a class body).
            self.emit_load_self_for_accessor(&format!("${}", name));
            // Call method
            let method_idx = self.code.add_constant(Value::str(attr_name.to_string()));
            self.code.emit(OpCode::CallMethod {
                name_idx: method_idx,
                arity: 0,
                modifier_idx: None,
                quoted: false,
                arg_sources_idx: None,
            });
            // `$.attr` is `self.attr` in *item* context — the `$` sigil itemizes a
            // list/array accessor result so it counts as a single element in list
            // context (e.g. `flat 0, $.a` sees `$.a` as one item). `@.attr` /
            // `%.attr` use their own list/hash-context reads; only the `$` form
            // itemizes here. A scalar accessor result is left unchanged.
            self.code.emit(OpCode::Itemize);
            return;
        }
        // $!attr (private twigil) — direct attribute access via local slot.
        if let Some(attr_name) = name.strip_prefix('!')
            && !attr_name.is_empty()
        {
            // `$!attr` requires `self`. In a method body `self` is a direct
            // local, so the bound attribute slot is read directly. Otherwise
            // (mainline, a plain `sub`, or a bare class-body statement) there is
            // no `self`: validate it at runtime via `GetSelfOrNoSelf`, which
            // raises X::Syntax::NoSelf when absent — matching `$.attr`. When a
            // `self` *is* reachable (a closure nested in a method) the validated
            // value is discarded and the attribute slot is read as before.
            if !self.local_map.contains_key("self") {
                let name_idx = self.code.add_constant(Value::str(format!("${}", name)));
                self.code.emit(OpCode::GetSelfOrNoSelf(name_idx));
                self.code.emit(OpCode::Pop);
            }
            let slot = self.alloc_local(name);
            self.code.emit(OpCode::GetLocal(slot));
            return;
        }
        // $CALLERS:: / $CALLERS::CALLERS:: variable access ("any caller scope").
        // Must precede the CALLER:: check: "CALLERS::x" also begins with "CALLER"
        // but the `::` boundary makes `parse_caller_prefix` reject it, so ordering
        // is not strictly required — but keeping the more specific prefix first is
        // clearer.
        if let Some((bare_name, depth)) = Self::parse_callers_prefix(name) {
            // Inside an immediate block, `CALLERS::` names the lexical parent
            // chain (the block's dynamic callers ARE its lexical outers), so it is
            // the `OUTERS::` walk — reliable slot reads instead of a runtime
            // caller-frame snapshot that the immediate block never populated.
            if depth == 1 && self.in_immediate_block() {
                self.emit_block_callers_var_access(bare_name);
                return;
            }
            let cascade = Self::callers_name_cascades(&bare_name);
            let name_idx = self.code.add_constant(Value::str(bare_name));
            self.code.emit(OpCode::GetCallersVar {
                name_idx,
                depth: depth as u32,
                cascade,
            });
            return;
        }
        // $CALLER:: / $CALLER::CALLER:: variable access
        if let Some((bare_name, depth)) = Self::parse_caller_prefix(name) {
            // Immediate-block `CALLER::` resolves lexically (see
            // `in_immediate_block`): its dynamic caller is its lexical parent.
            if depth == 1 && self.in_immediate_block() {
                self.emit_caller_outer_var_access(bare_name, 1);
                return;
            }
            let name_idx = self.code.add_constant(Value::str(bare_name));
            self.code.emit(OpCode::GetCallerVar {
                name_idx,
                depth: depth as u32,
            });
            return;
        }
        // $OUTERS:: variable access ("any outer lexical scope")
        if let Some(bare_name) = Self::parse_outers_prefix(name) {
            self.emit_outers_var_access(bare_name);
            return;
        }
        // $OUTER:: / $OUTER::OUTER:: variable access
        if let Some((bare_name, depth)) = Self::parse_outer_prefix(name) {
            self.emit_outer_var_access(bare_name, depth);
            return;
        }
        // $UNIT:: variable access — the compilation unit's outermost lexical
        // scope. `UNIT` names one scope (the top), so there is no depth chain.
        if let Some(bare_name) = name.strip_prefix("UNIT::") {
            self.emit_unit_var_access(bare_name.to_string());
            return;
        }
        // `$DYNAMIC::x` is `DYNAMIC::<$x>`.
        if name.starts_with("DYNAMIC::")
            && let Some(subscript) = super::pseudo_stash_store::caller_variable_as_subscript(
                &Expr::Var(name.to_string()),
            )
        {
            self.compile_expr(&subscript);
            return;
        }
        // X::Dynamic::Package: dynamic variables cannot have package-like names
        if Self::is_dynamic_package_var(name) {
            self.emit_dynamic_package_error(name);
            return;
        }
        // Track dynamic variable access for postdeclaration check
        if name.starts_with('*')
            && (!self.local_map.contains_key(name) || self.hoisted_dynamic_decls.contains(name))
        {
            self.accessed_dynamic_vars.insert(name.to_string());
        }
        // Slang variables ($~MAIN, $~Quote, $~Regex)
        if let Some(slang_name) = name.strip_prefix('~') {
            // TODO: `$*LANG.define_slang` ignores its name argument today, so
            // only the three built-in slangs exist; a module-defined slang
            // name would need recording at parse time to be accepted here.
            if !matches!(slang_name, "MAIN" | "Quote" | "Regex") {
                let mut attrs = std::collections::HashMap::new();
                attrs.insert(
                    "message".to_string(),
                    Value::str(format!("No grammar is known for slang '{slang_name}'")),
                );
                let err = Value::make_instance(Symbol::intern("X::AdHoc"), attrs);
                let idx = self.code.add_constant(err);
                self.code.emit(OpCode::LoadConst(idx));
                self.code.emit(OpCode::Die {
                    user_throw: false,
                    list_arg: false,
                });
                return;
            }
            let idx = self.code.add_constant(Value::str(slang_name.to_string()));
            self.code.emit(OpCode::LoadConst(idx));
        }
        // $?DISTRIBUTION resolves to the current distribution context, or Nil
        else if name == "?DISTRIBUTION" {
            let dist = self.current_distribution.clone().unwrap_or(Value::NIL);
            let idx = self.code.add_constant(dist);
            self.code.emit(OpCode::LoadConst(idx));
        }
        // Compile-time package/module variables
        else if name == "?PACKAGE" || name == "?MODULE" {
            let pkg = self
                .enclosing_package
                .as_deref()
                .unwrap_or(&self.current_package);
            let idx = self
                .code
                .add_constant(Value::package(crate::symbol::Symbol::intern(pkg)));
            self.code.emit(OpCode::LoadConst(idx));
        } else if name == "?CLASS"
            && !self.local_map.contains_key(name)
            && let Some(class) = self.static_class.as_deref()
        {
            let idx = self
                .code
                .add_constant(Value::package(crate::symbol::Symbol::intern(class)));
            self.code.emit(OpCode::LoadConst(idx));
        } else if (name == "?CLASS" || name == "?ROLE") && !self.local_map.contains_key(name) {
            let name_idx = self.code.add_constant(Value::str(name.to_string()));
            self.emit_read_by_name(name_idx);
        } else if name.starts_with('*') {
            // Dynamic variables (`$*x`) are dynamic-scope: even when `my $*x`
            // allocated a local slot, read straight from `env` by name so a
            // callee's `$*x = …` (which always writes env — dynamic scope) is
            // visible here WITHOUT the reverse `sync_locals_from_env` pull
            // (Slice F). Writes already reach env; the slot is now read-vestigial.
            self.emit_variable_read_by_name(name);
        } else if let Some(&slot) = self.local_map.get(name) {
            self.code.emit(OpCode::GetLocal(slot));
        } else {
            self.note_shadowed_outer_capture(name, false);
            self.emit_variable_read_by_name(name);
        }
    }

    /// Build the %?RESOURCES value for the current distribution context.
    /// Returns a Hash mapping resource keys to absolute paths on disk.
    /// Compile a regex value as `$_ ~~ /regex/`, so it matches against $_
    /// and sets $/ with the match result.
    /// The lexicals a regex literal must close over, or `None` when it is an
    /// ordinary literal that can load as a plain constant.
    ///
    /// Any pattern with at least one resolvable interpolated name qualifies —
    /// plain interpolation (`/$x/`, `/<$pat>/`) closes over its defining
    /// scope's *binding* exactly like a code-bearing pattern (`{ … }`,
    /// `<?{ … }>`, `:my`/`:let`): a stored regex re-parses its pattern on
    /// every match, so the match-site env is the wrong place to resolve a
    /// name once the regex has escaped the frame that built it (see
    /// `todo/tickets/stored-regex-loses-its-defining-scope-lexicals.md`, bug
    /// 1). Names are keyed the way `locals`/`env` key them, and paired with
    /// the creating frame's local slot when there is one.
    pub(super) fn regex_literal_closure_captures(&self, v: &Value) -> Option<Vec<(Symbol, u32)>> {
        let pattern = match v.view() {
            ValueView::Regex(p) => p.as_str().to_string(),
            ValueView::RegexWithAdverbs(a) => a.pattern.as_str().to_string(),
            _ => return None,
        };
        let mut captures: Vec<(Symbol, u32)> = Vec::new();
        for name in crate::opcode::CompiledCode::regex_closure_var_names(&pattern) {
            // `$_`, `$/` and the numeric captures are match state, never a
            // captured lexical; the engine installs them per match position.
            if name == "_" || name == "/" || name.chars().all(|c| c.is_ascii_digit()) {
                continue;
            }
            let sym = Symbol::intern(&name);
            if captures.iter().any(|(s, _)| *s == sym) {
                continue;
            }
            let slot = self
                .local_map
                .get(name.as_str())
                .copied()
                .unwrap_or(crate::opcode::NOT_A_LOCAL);
            captures.push((sym, slot));
        }
        // The prefix-only scan above sees `$current-decimal` as `$current`.
        // A kebab-case name is captured under its full spelling: a local of
        // a routine or closure frame from its slot, as a short name is, and
        // anything else from the outer-scope stores only (see
        // `OUTER_STORE_ONLY`). Left uncaptured, `$full-path` resolved at
        // match time in whatever frame ran the match, which a linked frame
        // (ADR-12529) answers from the program scope (#12478).
        for name in crate::opcode::CompiledCode::regex_kebab_var_names(&pattern) {
            let local = self.local_map.get(name.as_str()).copied();
            let slot = match local {
                Some(slot) => slot,
                None => crate::opcode::OUTER_STORE_ONLY,
            };
            let sym = Symbol::intern(&name);
            if !captures.iter().any(|(s, _)| *s == sym) {
                captures.push((sym, slot));
            }
        }
        captures.extend(self.regex_code_routine_captures(&pattern));
        (!captures.is_empty()).then_some(captures)
    }

    /// Whether a parser-created regex value must capture its defining frame's
    /// `$_`, and from where: `Some(slot)` (or `Some(NOT_A_LOCAL)` for `env`)
    /// when the value escapes (`{ /foo/ }`, `my $r = /foo/`). An env-held `$_`
    /// is captured as its container (`Interpreter::topic_container_cell`), so
    /// later assignments stay visible to `Regex.Bool` but rebinds do not
    /// (#9396); see `RegexClosure::topic`.
    pub(super) fn regex_literal_topic_capture(&self, v: &Value) -> Option<u32> {
        if !self.escaping_position
            || !matches!(v.view(), ValueView::Regex(_))
            || !regex_captures_topic()
        {
            return None;
        }
        Some(self.regex_topic_capture_slot())
    }

    /// Topic capture for an `Expr::RegexLiteral` (`rx/.../`) that the parser
    /// kept distinct from a plain `Expr::Literal`. The `:=` parser path can
    /// produce a plain literal, whose automatic path deliberately leaves
    /// `Regex.Bool` dynamic; a direct rx term in a returned closure needs the
    /// defining topic just like a slash regex.
    pub(super) fn regex_literal_topic_capture_for_rx(&self, v: &Value) -> Option<u32> {
        if !self.escaping_position
            || !regex_captures_topic()
            || !matches!(
                v.view(),
                ValueView::Regex(_) | ValueView::RegexWithAdverbs(_)
            )
        {
            return None;
        }
        Some(self.regex_topic_capture_slot())
    }

    fn regex_topic_capture_slot(&self) -> u32 {
        self.local_map
            .get("_")
            .copied()
            .unwrap_or(crate::opcode::NOT_A_LOCAL)
    }

    /// [`Compiler::regex_literal_closure_captures`], applied to a `token`/
    /// `rule` declaration's body instead of an `Expr::Literal` reached through
    /// ordinary expression compilation.
    ///
    /// A `token`/`rule` body is never compiled through `compile_expr`
    /// (ADR-0009: it stays a raw `Stmt::Expr(Expr::Literal(regex value))`
    /// payload on the declaration plan), so it never reaches the
    /// `LoadRegexClosure` emission a `/regex/` literal gets — without this, a
    /// name interpolated by `<{$x}>`/`<$x>` is silently dropped once the
    /// token/rule value outlives the frame that declared it (issue #8662).
    /// Scans every statement in `body` (skipping `SetLine` markers) for the
    /// declaration's own embedded regex literal.
    pub(super) fn token_decl_regex_captures(
        &self,
        body: &[Stmt],
    ) -> Option<std::sync::Arc<Vec<(Symbol, u32)>>> {
        for stmt in body {
            if let Some(v) = stmt.expr_constant()
                && let Some(captures) = self.regex_literal_closure_captures(&(v))
            {
                return Some(std::sync::Arc::new(captures));
            }
        }
        None
    }

    /// The locals in scope here whose name occurs in the pattern of the rule
    /// with `body` ([`crate::opcode::CompiledTokenDeclPlan::visible_slots`]).
    // Cost: O(n log n + n * p), n = locals in scope, p = the pattern's length.
    pub(super) fn locals_named_in_rule(&self, body: &[Stmt]) -> Vec<(Symbol, u32)> {
        let pattern = body.iter().rev().find_map(|stmt| {
            let value = stmt.expr_or_return_constant()?;
            match value.view() {
                ValueView::Regex(pattern) => Some(pattern.to_string()),
                ValueView::RegexWithAdverbs(a) => Some(a.pattern.to_string()),
                _ => None,
            }
        });
        let Some(pattern) = pattern else {
            return Vec::new();
        };
        let mut slots = self.local_slots_by_name();
        slots.retain(|(name, _)| {
            name.with_str(|name| pattern.contains(name.trim_start_matches(['$', '@', '%', '&'])))
        });
        slots
    }

    /// Record the variables that the pattern of a rule declared in this frame
    /// names, for the frame's own capture set: a rule has no code that reads
    /// them here (`CompiledCode::nested_routine_free_reads`).
    // Cost: O(c), c = `captures`, the names of its pattern.
    pub(super) fn note_token_reads(&mut self, captures: &[(Symbol, u32)]) {
        self.code
            .nested_routine_free_reads
            .push(captures.iter().map(|(name, _)| *name).collect());
    }

    pub(super) fn compile_match_regex(&mut self, v: &Value) {
        self.compile_match_regex_topic(v, true);
    }

    /// `compile_match_regex` for `m/.../` (`bare` false): an explicit match
    /// operator warns about, and still matches against, an undefined `$_`,
    /// where a bare `/.../` never starts a match (see
    /// `Interpreter::implicit_topic_is_undefined`).
    ///
    /// A `token { ... }`, `regex { ... }` or `rule { ... }` has no topic, so it
    /// stands for itself here.
    pub(super) fn compile_match_regex_topic(&mut self, v: &Value, bare: bool) {
        let declared = v
            .regex_source_tree()
            .is_some_and(|tree| tree.declaration_kind.is_some());
        if declared {
            let idx = self.code.add_constant(v.clone());
            self.code.emit(OpCode::LoadConst(idx));
            return;
        }
        // Load $_ as the LHS
        self.emit_variable_read_by_name("_");
        // SmartMatchExpr will set $_ to LHS, run RHS, then smartmatch
        // Plain Regex literal: compile-time half of the Slice 6.3 step 2
        // gate (the runtime half — pending_local_updates / `$/`-as-local — is in
        // the smartmatch op).
        let rhs_pure_regex = matches!(v.view(), ValueView::Regex(_));
        let sm_idx = self.code.emit(OpCode::SmartMatchExpr {
            rhs_end: 0,
            negate: false,
            lhs: Some(Box::new(crate::opcode::SmartMatchLhs::Var {
                name: "_".to_string(),
                slot: self.local_map.get("_").copied(),
                // Synthesized topic: this is a bare `/regex/`, not `$_ ~~ /regex/`.
                implicit_topic: bare,
                match_term: true,
                boxed_native: false,
                native_declared: None,
            })),
            // Standalone m// (not in ~~ context) returns Nil on failure, not False.
            // Setting this to false makes smart_match_op return $/ (Nil) on failure.
            rhs_is_match_regex: false,
            // LHS here is `$_`, a writable container.
            rhs_pure_regex,
            // The RHS is the regex constant, not the topic.
            rhs_is_bare_topic: false,
        });
        self.compile_match_regex_rhs_value(v);
        self.code.patch_smart_match_rhs_end(sm_idx);
    }

    /// Whether `name`, used in a routine, can only be the variable of the
    /// unit's own scope: a look-up by name finds it, as nothing nearer
    /// declares the name, this body included.
    // Cost: as `EnclosingNames::contains`, plus O(s), s = open scopes.
    fn names_unit_variable_only(&self, name: &str) -> bool {
        !self.detached_from_scopes
            && !self.body_statement_unit
            && self.enclosing_local_names.is_of_unit_scope_only(name)
            && !self.local_map.contains_key(name)
            && !self.local_scopes.iter().any(|f| f.declares(name))
            && !self.package_scope_declares(name)
            && !self.package_body_lexicals.contains(name)
            && !self.outside_eval_scope_declares(name)
    }

    /// Whether code in the regex literal `v` names a variable that a scope
    /// around this one declares: the code runs apart from the routine, and of
    /// two such variables it finds the outer one unless the literal holds the
    /// nearer.
    // Cost: O(p) for a pattern without a block, p = its length; else as
    // `regex_literal_closure_captures`, plus one probe per name.
    fn regex_code_names_outer_variable(&self, v: &Value) -> bool {
        let has_block = match v.view() {
            ValueView::Regex(pattern) => pattern.contains('{'),
            ValueView::RegexWithAdverbs(regex) => regex.pattern.contains('{'),
            _ => false,
        };
        has_block
            && self.regex_literal_closure_captures(v).is_some_and(|names| {
                // A block of a routine that is compiled apart does not know
                // which of its own variables hide one.
                let apart =
                    self.lexically_in_routine && (self.is_mainline || self.unit_tail_on_stack);
                names.iter().any(|(sym, _)| {
                    let name = sym.as_str();
                    self.enclosing_scope_may_declare(name) && !self.names_unit_variable_only(name)
                        || self.routine_scoped_names.contains(name)
                        || apart && self.local_map.contains_key(name)
                })
            })
    }

    /// Load an `m/.../` literal's regex value as a smartmatch RHS: a plain
    /// constant, or a closure when it carries interpolating `"..."` atoms,
    /// whose compiled qq thunks must ride on the value (see
    /// [`Compiler::compile_regex_qq_thunks`]), calls a `my regex` of a block
    /// around it, or has code that names a variable of a scope further out.
    pub(super) fn compile_match_regex_rhs_value(&mut self, v: &Value) {
        let calls_rule = match v.view() {
            ValueView::Regex(pattern) => !self.regex_rule_captures(&pattern).is_empty(),
            ValueView::RegexWithAdverbs(regex) => {
                !self.regex_rule_captures(&regex.pattern).is_empty()
            }
            _ => false,
        };
        if !calls_rule
            && Self::regex_qq_thunk_bodies(v).is_empty()
            && !self.regex_code_names_outer_variable(v)
        {
            let idx = self.code.add_constant(v.clone());
            self.code.emit(OpCode::LoadConst(idx));
        } else {
            self.compile_literal_constant(v);
        }
    }

    /// Like [`Compiler::compile_match_regex`], but for `m:p(EXPR)/.../` /
    /// `m:c(EXPR)/.../` whose `:pos`/`:continue` argument is not a compile-time
    /// literal (`Expr::MatchRegexDynamicAdverbs`): matches against `$_`, with
    /// the position(s) re-evaluated fresh at every match.
    pub(super) fn compile_match_regex_dynamic(
        &mut self,
        v: &crate::ast::regex_lit::RegexLit,
        adverbs: DynamicMatchAdverbs<'_>,
    ) {
        self.emit_variable_read_by_name("_");
        let sm_idx = self.code.emit(OpCode::SmartMatchExpr {
            rhs_end: 0,
            negate: false,
            lhs: Some(Box::new(crate::opcode::SmartMatchLhs::Var {
                name: "_".to_string(),
                slot: self.local_map.get("_").copied(),
                // An explicit `m:p(...)/.../` match, not a bare regex.
                implicit_topic: false,
                match_term: true,
                boxed_native: false,
                native_declared: None,
            })),
            rhs_is_match_regex: false,
            // Carries a `:pos`/`:continue` adverb, so never a "plain" regex.
            rhs_pure_regex: false,
            rhs_is_bare_topic: false,
        });
        self.compile_regex_value_with_dynamic_adverbs(v, adverbs);
        self.code.patch_smart_match_rhs_end(sm_idx);
    }

    /// Push a regex-with-adverbs constant, then patch in any dynamically
    /// evaluated `:pos(EXPR)` / `:continue(EXPR)` position — the shared RHS
    /// half of both [`Compiler::compile_match_regex_dynamic`] (bare `m//`
    /// against `$_`) and the explicit `LHS ~~ m:p(EXPR)/.../` smartmatch path.
    pub(super) fn compile_regex_value_with_dynamic_adverbs(
        &mut self,
        v: &crate::ast::regex_lit::RegexLit,
        adverbs: DynamicMatchAdverbs<'_>,
    ) {
        self.compile_match_regex_rhs_value(&v.to_value());
        for (expr, patch) in [
            (adverbs.pos, OpCode::PatchRegexAdverbPos),
            (adverbs.continue_, OpCode::PatchRegexAdverbContinue),
            (adverbs.nth, OpCode::PatchRegexAdverbNth),
            (adverbs.x, OpCode::PatchRegexAdverbX),
        ] {
            if let Some(e) = expr {
                self.compile_expr(e);
                self.code.emit(patch);
            }
        }
    }
}

/// The arguments of an `m//` that are evaluated where the match runs (see
/// `Expr::MatchRegexDynamicAdverbs`), each patched onto the regex value.
#[derive(Clone, Copy)]
pub(super) struct DynamicMatchAdverbs<'a> {
    pub(super) pos: Option<&'a Expr>,
    pub(super) continue_: Option<&'a Expr>,
    pub(super) nth: Option<&'a Expr>,
    pub(super) x: Option<&'a Expr>,
}

impl<'a> DynamicMatchAdverbs<'a> {
    /// The arguments of `expr` when it is an `Expr::MatchRegexDynamicAdverbs`.
    // Cost: O(1).
    pub(super) fn of(expr: &'a Expr) -> Option<(&'a crate::ast::regex_lit::RegexLit, Self)> {
        let Expr::MatchRegexDynamicAdverbs {
            value,
            pos_expr,
            continue_expr,
            nth_expr,
            x_expr,
        } = expr
        else {
            return None;
        };
        Some((
            value,
            Self {
                pos: pos_expr.as_deref(),
                continue_: continue_expr.as_deref(),
                nth: nth_expr.as_deref(),
                x: x_expr.as_deref(),
            },
        ))
    }
}

/// ADR-0039 slice 2 reduction harness. `MUTSU_SLOT_READ_FILTER` restricts the
/// container read flip to a comma-separated list of sigiled names;
/// `MUTSU_SLOT_READ_DUMP` prints every name the flip would apply to. Together
/// they turn "a 3000-line vendored library misbehaves" into "one variable" by
/// delta debugging over the names a run touches — the reduction that found
/// attempt 3's blocker (see ADR-0039 §12). Both are inert when unset.
fn slot_read_filter() -> Option<&'static Vec<String>> {
    static FILTER: std::sync::OnceLock<Option<Vec<String>>> = std::sync::OnceLock::new();
    FILTER
        .get_or_init(|| {
            std::env::var("MUTSU_SLOT_READ_FILTER").ok().map(|raw| {
                raw.split(',')
                    .map(|s| s.trim().to_string())
                    .filter(|s| !s.is_empty())
                    .collect()
            })
        })
        .as_ref()
}

impl Compiler {
    /// ADR-0039 slice 2: the local slot an `@`/`%` READ resolves to, or `None`
    /// when the read must stay on the by-name `GetArrayVar`/`GetHashVar` path.
    ///
    /// A container read compiled to `GetLocal(slot)` is what makes container
    /// lexical scoping *lexical*: a same-named declaration in an unrelated
    /// scope can no longer hijack it, because the read never consults `env` by
    /// name (§1.2, §4.2 first bullet). Uppercase aggregate names are included
    /// when they are known locals; `@IP` is a legal lexical name, even though
    /// uppercase names are otherwise kept out of the plain-user-lexical
    /// capture classification because they can also denote types.
    ///
    /// The flip is restricted to **plain user lexicals**, and that restriction
    /// is a requirement rather than a safety margin (§12). The by-name read's
    /// tail is load-bearing for every other shape: its `None` arm supplies the
    /// empty container that makes `%_` read as `{}` on the fast
    /// method-dispatch path that deliberately leaves it unbound, and its
    /// cascade is the only route by which `%!attr`/`%.attr` reach `self`'s
    /// attribute cell and `@*dyn` / `%?RESOURCES` / `::`-qualified names
    /// resolve at all. Those are not lexical bindings of this frame; slice 2 is
    /// about the ones that are. Any future widening has to supply those
    /// behaviours first.
    pub(super) fn container_read_slot(&self, sigiled: &str) -> Option<u32> {
        let local_uppercase_aggregate = self.local_map.contains_key(sigiled)
            && sigiled.strip_prefix(['@', '%']).is_some_and(|name| {
                name.chars().next().is_some_and(|c| c.is_ascii_uppercase())
                    && name.chars().all(|c| c.is_ascii_alphanumeric() || c == '_')
            });
        if !Self::container_slot_read_applies(sigiled) && !local_uppercase_aggregate {
            return None;
        }
        let &slot = self.local_map.get(sigiled)?;
        Some(slot)
    }

    /// Whether an expression-position declaration is a scalar bind
    /// (`(my $x := EXPR)`). Like the statement form it takes a declaration slot,
    /// so each execution declares a fresh cell: a later `$q := $x` then aliases
    /// that cell rather than the name `x`, which a repeated declaration (a loop
    /// body) would otherwise re-bind underneath it.
    // Cost: O(t), t = the declaration's traits.
    pub(super) fn is_scalar_bind_decl(
        name: &str,
        bind: Option<crate::ast::bind_decl::BindKind>,
    ) -> bool {
        !name.starts_with('@')
            && !name.starts_with('%')
            && !name.starts_with('&')
            && bind == Some(crate::ast::bind_decl::BindKind::Scalar)
    }

    /// Whether ADR-0039 slice 2's read flip covers `sigiled` at all — the
    /// name-shape predicate of [`Compiler::container_read_slot`], without
    /// requiring that a slot already exists.
    ///
    /// The declaration side has to ask the same question: a container
    /// declaration compiled in EXPRESSION position (`(my @a).push: ...`)
    /// allocated no slot unless it shadowed an active outer, storing into `env`
    /// alone. `local_map` is monotonic in the default build, so a popped
    /// sibling block's `@a` slot stays reachable and the read resolved to a
    /// slot the declaration never wrote (`{ my @a = 5,7,9 } (my @a).push: $_
    /// for ^3`). `declare_local` resolves get-or-create by name in the default
    /// build, so declaring here reuses the very slot the read resolves to.
    ///
    /// The staging temp of a list-assigning declaration
    /// (`my ($a, $b) = EXPR`, `rakuast::signature_expand`) qualifies too,
    /// although its `__` name is not a plain user lexical: only the
    /// declaration's own synthetic block reads it, so its slot is its only
    /// home. Read by name, it cost each destructure an env walk and kept the
    /// temp's store mirrored into env (#16897).
    pub(super) fn container_slot_read_applies(sigiled: &str) -> bool {
        if crate::ast::signature_decl::is_staging_name(sigiled) {
            return true;
        }
        if !sigiled.starts_with(['@', '%']) || !crate::env::is_plain_user_lexical(sigiled) {
            return false;
        }
        match slot_read_filter() {
            Some(filter) => filter.iter().any(|n| n == sigiled),
            None => true,
        }
    }
}

/// Whether a regex literal captures its defining scope's `$_` for
/// `Regex.Bool`. Under `use v6.c` it does not: rakudo's 6.c `Regex.Bool`
/// matches against the `$_` of the scope that boolifies it, so
/// `my $r := rx/a/; <a>.map({ so $r })` is `(True)` there and `(False)` from
/// 6.d on.
// Cost: O(1).
fn regex_captures_topic() -> bool {
    !super::compile_inputs::current_language_version_starts_with("6.c")
}
