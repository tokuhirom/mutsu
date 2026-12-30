use super::*;

/// The loose word-logical chain (`or`/`xor`/`orelse` over `and`/`andthen`/
/// `notandthen`) around conditionals. The word-logicals are looser than `?? !!`,
/// so each operand is a whole conditional: `a xor b ?? c !! d and e` is
/// `a xor ((b ?? c !! d) and e)`. `operand` parses one.
pub(super) fn word_logical_chain(
    input: &str,
    mode: ExprMode,
    operand: impl for<'b> Fn(&'b str, ExprMode) -> PResult<'b, Expr>,
) -> PResult<'_, Expr> {
    let (rest, left) = operand(input, mode)?;
    if mode == ExprMode::ListopArg {
        return Ok((rest, left));
    }
    let chain = WordChain {
        mode: Some(mode),
        operand: &|r| operand(r, mode),
    };
    chain.climb(input, rest, left, i32::MIN)
}

/// A chain of word-logicals and of the operators declared at their level.
struct WordChain<'o> {
    /// The mode of an expression's own chain, whose operands know the sigil on
    /// their left; `None` for a chain that continues a statement.
    mode: Option<ExprMode>,
    /// Reads one operand.
    operand: &'o dyn for<'b> Fn(&'b str) -> PResult<'b, Expr>,
}

impl WordChain<'_> {
    /// Applies the operators at `rest` that are at least as tight as
    /// `min_level` to `left`, which was read from `start`.
    // Cost: O(n), n = length of the chain.
    fn climb<'a>(
        &self,
        start: &str,
        mut rest: &'a str,
        mut left: Expr,
        min_level: i32,
    ) -> PResult<'a, Expr> {
        use crate::parser::stmt::simple::{
            PREC_WORD_AND, PREC_WORD_OR, declared_word_level_infix, is_user_defined_infix,
            lookup_custom_infix_precedence,
        };
        // The level of the operator before, and that operator.
        let mut chain = (i32::MIN, None);
        loop {
            let (r, _) = ws(rest)?;
            // No operator of this level can start here (ADR-19807 stage 1).
            if crate::parser::expr::no_infix_at(r) {
                break;
            }
            let Some((op, len)) = parse_word_logical_op(r) else {
                break;
            };
            let core_level = match op {
                LogicalOp::Or | LogicalOp::XorXor | LogicalOp::OrElse => PREC_WORD_OR,
                LogicalOp::Declared => match declared_word_level_infix(r) {
                    Some((level, _)) => level,
                    None => break,
                },
                _ => PREC_WORD_AND,
            };
            // A declared `infix:<andthen>` is called; `and`, `or` and `xor` are
            // the compiler's own.
            let declared = op == LogicalOp::Declared
                || (crate::parser::expr::any_user_infix()
                    && matches!(
                        op,
                        LogicalOp::AndThen | LogicalOp::OrElse | LogicalOp::NotAndThen
                    )
                    && is_user_defined_infix(r[..len].trim_start_matches(['!', 'S'])));
            let level = if declared {
                lookup_custom_infix_precedence(r[..len].trim_start_matches(['!', 'S']))
                    .unwrap_or(core_level)
            } else {
                core_level
            };
            if level < min_level {
                break;
            }
            if declared {
                let taken = super::try_custom_infix_word(r, &mut left, level - 1, level, &|s| {
                    self.right_operand(s, level)
                })?;
                let Some(new_rest) = taken else { break };
                rest = new_rest;
                continue;
            }
            let form = crate::parser::expr::operators::word_logical_form(r, op);
            let negated = r.starts_with('!');
            if chain.0 != level {
                chain = (level, None);
            }
            super::logic_worry::reject_mixed_operators(&mut chain.1, op, &r[..len])?;
            super::logic_worry::warn_uncurried_whatever(&left, &r[..len], start);
            let (r, _) = ws(&r[len..])?;
            let (r, right) = match self.mode {
                Some(mode) => {
                    let expected = if level == PREC_WORD_OR {
                        "expected expression after 'or'/'xor'/'orelse'"
                    } else {
                        "expected expression after 'and'/'andthen'/'notandthen'"
                    };
                    word_logical_right(r, &left, mode, expected, |r| self.right_operand(r, level))?
                }
                None => {
                    let (after, right) = self.right_operand(r, level)?;
                    crate::parser::primary::sunk_spans::note_operand(r, after);
                    (after, right)
                }
            };
            // `1 or 2 ==> f()` feeds the whole `1 or 2`.
            left = super::feed::under_feed(right, |right| {
                crate::parser::expr::operators::negate_word_logical(
                    negated,
                    Expr::Binary {
                        left: Box::new(left),
                        op: op.token_kind(),
                        right: Box::new(right),
                        form,
                    },
                )
            });
            rest = r;
        }
        Ok((rest, left))
    }

    /// The right operand of an operator of `level`: an operand, with the
    /// tighter operators after it.
    // Cost: O(n), n = length of the operand.
    fn right_operand<'a>(&self, input: &'a str, level: i32) -> PResult<'a, Expr> {
        let (rest, first) = (self.operand)(input)?;
        self.climb(input, rest, first, level + 1)
    }
}

/// Continue parsing a statement-level word-logical chain, given an
/// already-parsed leftmost operand (`seed`) and the input positioned *at* the
/// first word-logical operator.
///
/// Used by the hand-rolled statement-level assignment / declaration / `return`
/// parsers: after the RHS is parsed with `expression_no_word_logical` (which
/// stops before the loose word-logicals), the trailing `... and ...` is parsed
/// here with `seed` (typically a re-read of the just-assigned variable) as the
/// left operand. The precedence mirrors [`word_logical_chain`]
/// (`or`/`xor`/`orelse` looser than `and`/`andthen`/`notandthen`), but — because
/// this runs at *statement* level, where the comma is looser than `=` yet the
/// word-logicals are looser still — each operand absorbs a full comma list
/// (`X = 1, 2 and 3, 4` → `(X = 1, 2) and (3, 4)`).
pub fn word_logical_tail(input: &str, seed: Expr) -> PResult<'_, Expr> {
    WordChain {
        mode: None,
        operand: &wl_operand,
    }
    .climb(input, input, seed, i32::MIN)
}

/// The word-logicals after a pair that ended an expression: they are looser
/// than `=>`, so `1 => 2 and 3` is `(1 => 2) and 3`. Each further operand may be
/// a pair too.
// Cost: O(n), n = length of the rest of the chain.
pub fn word_logical_after_pair(input: &str, seed: Expr) -> PResult<'_, Expr> {
    let chain = WordChain {
        mode: None,
        operand: &pair_operand,
    };
    // `0 or 1 => 2 and 3`: an `and` belongs to the last operand of the `or`.
    if let Expr::Binary {
        left,
        op: op @ (TokenKind::OrWord | TokenKind::XorXor | TokenKind::OrElse),
        right,
        form,
    } = seed
    {
        let tighter = crate::parser::stmt::simple::PREC_WORD_OR + 1;
        let (rest, right) = chain.climb(input, input, *right, tighter)?;
        let seed = Expr::Binary {
            left,
            op,
            right: Box::new(right),
            form,
        };
        return chain.climb(input, rest, seed, i32::MIN);
    }
    chain.climb(input, input, seed, i32::MIN)
}

/// Comma lists joined by the word logicals that are tighter than `level`.
// Cost: O(n), n = length of the expression.
pub(super) fn word_logicals_tighter_than(input: &str, level: i32) -> PResult<'_, Expr> {
    let chain = WordChain {
        mode: None,
        operand: &wl_operand,
    };
    let (rest, first) = wl_operand(input)?;
    chain.climb(input, rest, first, level + 1)
}

/// One operand of [`word_logical_after_pair`]: a conditional, or a pair of them.
// Cost: O(n), n = length of the operand.
fn pair_operand(input: &str) -> PResult<'_, Expr> {
    let (rest, expr) = super::conditional_mode(input, ExprMode::Full)?;
    match crate::parser::expr::fat_arrow_pair(input, rest, &expr)? {
        Some(pair) => Ok(pair),
        None => Ok((rest, expr)),
    }
}

/// Word-logical operand at statement level: a comma list whose elements stop
/// before the word-logicals.
fn wl_operand(input: &str) -> PResult<'_, Expr> {
    crate::parser::stmt::assign::parse_comma_or_expr_no_word_logical(input)
}

/// The right operand of a loose word-logical after `left`, whose sigil decides
/// how a nested assignment reads (`$x.say andthen $x = 2`).
// Cost: O(1) besides `parse`.
fn word_logical_right<'a>(
    input: &'a str,
    left: &Expr,
    mode: ExprMode,
    expected: &'static str,
    parse: impl FnOnce(&'a str) -> PResult<'a, Expr>,
) -> PResult<'a, Expr> {
    use crate::ast::left_sigil::{LeftSigil, after, inherit};
    let parsed = inherit(input, after(LeftSigil::Unset, left), || parse(input));
    if let Ok((rest, _)) = &parsed {
        crate::parser::primary::sunk_spans::note_operand(input, rest);
    }
    if mode == ExprMode::Full {
        parsed.map_err(|err| enrich_expected_error(err, expected, input.len()))
    } else {
        parsed
    }
}

/// Whether `expr` names a container by some other form than a variable: an
/// element, a method or routine call (`$.x` too), a symbolic name or a
/// parenthesized term.
// Cost: O(1).
fn is_assignable_expression(expr: &Expr) -> bool {
    if let Expr::Var(name) | Expr::ArrayVar(name) | Expr::HashVar(name) = expr {
        return name.starts_with('.');
    }
    matches!(
        expr,
        Expr::Index { .. }
            | Expr::MultiDimIndex { .. }
            | Expr::MethodCall { .. }
            | Expr::Call { .. }
            | Expr::SymbolicDeref { .. }
            | Expr::Grouped(_)
    )
}

pub fn assign_not_expr_mode(input: &str, mode: ExprMode) -> PResult<'_, Expr> {
    let (rest, expr) = not_expr_mode(input, mode)?;
    let (r, _) = ws(rest)?;

    // Longest-token rule (Raku LTM): a user-declared *symbol* infix operator that
    // starts here and is LONGER than the assignment operator that would otherwise
    // match (`infix:<-=->` vs the compound `-=`; `infix:<=...>` vs `=`) is that
    // infix, not an assignment. Leave it unconsumed so the enclosing list-infix
    // layer parses it. Before the list-infix layer moved above item assignment,
    // this collision was resolved for free — the infix was consumed inside the
    // operand chain (below this compound-assignment check).
    let assign_len = if let Some((after_op, _)) = parse_compound_assign_op(r) {
        r.len() - after_op.len()
    } else if r.starts_with(":=") && !r.starts_with("::=") {
        2
    } else if r.starts_with('=')
        && !r.starts_with("==")
        && !r.starts_with("=>")
        && !r.starts_with("=:=")
        && !r.starts_with("=~=")
    {
        1
    } else {
        0
    };
    if assign_len > 0
        && let Some((_, ulen)) = crate::parser::stmt::simple::match_user_declared_infix_symbol_op(r)
        && ulen > assign_len
    {
        return Ok((rest, expr));
    }

    // Try compound assignment operators (+=, *=, //=, etc.) before simple =
    if !matches!(mode, ExprMode::NoSequenceNoFeed | ExprMode::ListopArg)
        && let Some((after_op, op)) = parse_compound_assign_op(r)
    {
        let (after_ws, _) = ws(after_op)?;
        let comma_level = matches!(op, crate::parser::stmt::assign::CompoundAssignOp::Comma);
        if let Some((r, rhs)) = crate::parser::parse_result::matched(
            super::assign::compound_source(&expr, after_ws, comma_level, mode),
        )? && let Ok(compound) = crate::parser::stmt::assign::written_compound_assignment(
            expr.clone(),
            op,
            crate::ast::parsed::CompoundMeta::Plain,
            rhs,
        ) {
            check_self_referential_assign(input, operand_sigil(&expr, input), op)?;
            return Ok((r, compound));
        }
    }
    // `$s (|)= 1`: a set operator's compound assignment.
    if !matches!(mode, ExprMode::NoSequenceNoFeed | ExprMode::ListopArg)
        && let Some((after_op, spelling)) =
            crate::parser::stmt::assign::parse_set_compound_assign_op(r)
    {
        let (after_ws, _) = ws(after_op)?;
        if let Some((r, rhs)) = crate::parser::parse_result::matched(
            super::assign::compound_source(&expr, after_ws, false, mode),
        )? {
            return Ok((
                r,
                crate::parser::stmt::assign::written_set_assignment(expr, spelling, rhs),
            ));
        }
    }

    // Bracket meta-op compound assignment on an lvalue that is no variable:
    // `%h<k> [R//]= $v`, `@a[$i] [+]= 1`, `$o.x [+]= 1`, `$::($n) [+]= 1`. A bare-variable LHS is handled by the dedicated
    // statement-level / call-argument assign paths (which need `expression()` to
    // NOT swallow the `[op]=`, so their comma-boundary logic keeps working) — only
    // the others, which reach here as the parsed `expr`, need this branch.
    // The list-infix / arithmetic loops above bail on `[op]=` so `r` still starts
    // with it.
    if is_assignable_expression(&expr)
        && let Some((after_op, meta, op)) =
            crate::parser::stmt::assign::parse_bracket_meta_assign_op(r)
    {
        let depth = r.chars().take_while(|ch| *ch == '[').count();
        let (after_ws, _) = ws(after_op)?;
        if let Ok((r, rhs)) = parse_assignment_rhs_mode(after_ws, mode)
            && let Ok(result) = crate::parser::stmt::assign::written_bracketed_meta_assignment(
                expr.clone(),
                &meta,
                depth,
                op,
                rhs,
            )
        {
            return Ok((r, result));
        }
    }

    // Word-operator compound assignment (`div=`, `mod=`, `gcd=`, `x=`, and
    // user-declared operators). Handled here — not only at the statement level —
    // so it parses as the operand of a looser operator, e.g. the right side of
    // `and`/`or`: `@f.push($p) and $n div= $p while ...` (surfaced by
    // Prime::Factor). The multiplicative parser leaves `div=` alone (see
    // `word_infix_at`), so `not_expr_mode` above returns the bare lvalue here.
    if let Some((after_op, op_name)) = parse_custom_compound_assign_op(r) {
        let (after_ws, _) = ws(after_op)?;
        if let Some((r, rhs)) = crate::parser::parse_result::matched(
            super::assign::compound_source(&expr, after_ws, false, mode),
        )? && let Ok(result) = crate::parser::stmt::assign::written_routine_compound_assignment(
            expr.clone(),
            op_name,
            rhs,
        ) {
            return Ok((r, result));
        }
    }

    // Binding (`:=`) is an expression-level operator at item-assignment
    // precedence (raku), so it must work unparenthesized after `return`, in a
    // declarator RHS, etc. -- e.g. `return @!specs := @specs`. mutsu otherwise
    // only handled `:=` at the statement level. Compile-time `::=` is left to
    // its own statement-level handler. Only simple sigil-variable lvalues bind
    // here; other lvalue shapes (bareword pseudo-packages like `OUTER`, call
    // results, indexed elements) fall through to the statement-level handler,
    // which validates them and throws X::Bind where appropriate.
    if r.starts_with(":=") && !r.starts_with("::=") {
        let after = &r[2..];
        let (after, _) = ws(after)?;
        // A bind is looser than the comma: its value is the rest of the list
        // (`@a[@i] := 8, 9`).
        // Where a comma ends the expression it takes one item.
        let source = if super::brace_goal::ends_at_comma() {
            super::assign::item_assignment_rhs(after, mode)
        } else {
            crate::parser::stmt::assign::parse_comma_or_expr_no_word_logical(after)
        };
        if let Ok((r2, rhs)) = source {
            match expr.clone() {
                // A signature literal is a target (`:($a, $b) := (1, 2)`).
                call if crate::ast::signature_bind::run_time_signature_literal(&call).is_some() => {
                }
                Expr::Grouped(_) | Expr::MethodCall { .. } => {
                    return Err(PError::no_bind_target(input));
                }
                // `[term := 2]`: the scope check refuses it by name. A
                // pseudo-package is left to the statement.
                Expr::BareWord(name)
                    if !crate::qualified::is_qualified_str(&name)
                        && !crate::parser::primary::var::is_pseudo_package(&name) =>
                {
                    return Ok((
                        r2,
                        Expr::AssignExpr {
                            name: crate::term_names::bareword_target_key(&name),
                            expr: Box::new(rhs),
                            is_bind: true,
                        },
                    ));
                }
                Expr::Var(name) => {
                    return Ok((
                        r2,
                        Expr::AssignExpr {
                            name,
                            expr: Box::new(rhs),
                            is_bind: true,
                        },
                    ));
                }
                Expr::ArrayVar(name) => {
                    return Ok((
                        r2,
                        Expr::AssignExpr {
                            name: format!("@{name}"),
                            expr: Box::new(rhs),
                            is_bind: true,
                        },
                    ));
                }
                Expr::HashVar(name) => {
                    return Ok((
                        r2,
                        Expr::AssignExpr {
                            name: format!("%{name}"),
                            expr: Box::new(rhs),
                            is_bind: true,
                        },
                    ));
                }
                Expr::MultiDimIndex {
                    target,
                    dimensions,
                    is_positional,
                } if matches!(
                    target.as_ref(),
                    Expr::ArrayVar(_) | Expr::HashVar(_) | Expr::Var(_) | Expr::PseudoStash(_)
                ) =>
                {
                    return Ok((
                        r2,
                        crate::parser::index_bind_expr(
                            target,
                            Box::new(Expr::ArrayLiteral(dimensions)),
                            is_positional,
                            crate::ast::IndexSpelling::SemicolonDimensions,
                            rhs,
                        ),
                    ));
                }
                // Indexed element bind: `%h<k> := v`, `@a[i] := v`. Desugar to an
                // IndexAssign whose value is an `Expr::IndexBindValue`
                // node so the VM takes *bind* (not assign) semantics — matching
                // the statement-level handler. This lets an indexed bind parse in
                // expression context (`my $c = %h<k> := v`, `$c = %h<k> := X.new: ...`,
                // `return @a[i] := v`); previously only simple sigil variables bound
                // here and indexed lvalues were left to the statement-level handler,
                // which is absent in expression context.
                //
                // Only a single-element bind on a plain sigil-variable target is
                // handled here. Slice binds (`@a[0,1] := 4,5`), Whatever-index binds
                // (`@a[*-1] := 42`, illegal → X::Bind::Slice), and binds into a
                // non-variable target (`(1,2)[0] := 3`, `10[0] := 1`, → X::Bind) must
                // keep falling through to the statement-level handler, which
                // distributes/validates them. Guard on those so this fast path does
                // not shadow that handling.
                Expr::Index {
                    target,
                    index,
                    is_positional,
                    spelling,
                } if (is_bindable_index_target(target.as_ref())
                    && !is_slice_or_whatever_index(index.as_ref()))
                    || is_chained_slice_bind_target(target.as_ref(), index.as_ref()) =>
                {
                    // Indexed bind RHSs are values too: preserve a compound
                    // `*` expression as WhateverCode instead of evaluating it
                    // as Numeric(Whatever). This expression-context path is
                    // reached before the statement-level indexed-bind parser.
                    return Ok((
                        r2,
                        crate::parser::index_bind_expr(target, index, is_positional, spelling, rhs),
                    ));
                }
                // `$::($p)::A::x := v`, `::($p)::A := v`: a run-time name.
                target => {
                    if let Ok(bind) = crate::rakuast::indirect_symbol_bind(target, rhs) {
                        return Ok((r2, bind));
                    }
                }
            }
        }
    }

    // Atomic compound assignment on an array / hash element: `@a[0] ⚛+= 5`,
    // `%h<k> ⚛-= 2` (#12005). A variable target is parsed by the statement-level
    // sites (`stmt/assign/`); an element target is only ever reached here, as the
    // parsed `expr`. Like `+=` it is an item assignment, so the right-hand side
    // stops before the comma.
    if let Some((after_atomic, negate)) =
        crate::parser::stmt::assign::strip_atomic_compound_assign(r)
    {
        let target = unwrap_grouped_lvalue(expr.clone());
        if crate::parser::expr::is_atomic_elem_target(&target) || matches!(target, Expr::Var(_)) {
            let (r2, _) = ws(after_atomic)?;
            let (r2, rhs) = item_expr(r2, mode)?;
            return Ok((
                r2,
                crate::parser::stmt::assign::atomic_compound_call(target, rhs, negate),
            ));
        }
    }

    // Atomic store in EXPRESSION position: `return unless $!stale ⚛== 1`
    // (Selkie). `⚛=` was recognised only by the statement-level and
    // parenthesized assignment parsers, so a bare `$x ⚛= 1` as a statement
    // modifier's condition — or anywhere else an expression is wanted — did
    // not parse at all. It is an item assignment like `=`, so its right-hand
    // side stops before the comma. `strip_atomic_store_assign` also accepts
    // the `⚛==` metaoperator spelling.
    if let Some(after_atomic) = crate::parser::stmt::assign::strip_atomic_store_assign(r) {
        let (r2, _) = ws(after_atomic)?;
        let (r2, rhs) = item_expr(r2, mode)?;
        return match unwrap_grouped_lvalue(expr) {
            Expr::Var(name) => Ok((r2, crate::ast::atomic_op::store_var(name, rhs))),
            target => crate::parser::stmt::assign::atomic_elem_store_call(&target, rhs)
                .map(|store| (r2, store))
                .ok_or_else(|| PError::expected_at("atomic assignment target", r)),
        };
    }

    // `[=]` and `S=` assign to one item, whatever the target (`@a [=] 1, 2` is
    // `(@a = 1), 2`).
    let after_item_assign = crate::parser::stmt::assign::after_item_assign(r);
    let eq_len = if let Some(after) = after_item_assign {
        r.len() - after.len()
    } else if r.starts_with('=') && !r.starts_with("==") && !r.starts_with("=>") {
        1
    } else {
        return Ok((rest, expr));
    };

    let r = &r[eq_len..];
    let (r, _) = ws(r)?;
    let after_equals = r;
    // Item assignment (`=`) to a bare scalar variable binds TIGHTER than the
    // comma operator, so an embedded `$x = 1, 2` parses as `($x = 1), 2`. List
    // assignment to an `@`/`%` container — and the parenthesized list-lvalue form
    // `($x) = 1, 2` — keeps the comma-absorbing RHS. We test the pre-unwrap
    // expression so a grouped `($x)` stays on the list-assignment path. (The
    // statement-level counterpart lives in `stmt/assign.rs::assign_stmt`.)
    // A symbolic scalar deref (`$::('name') = ...`) is an item assignment too, so
    // it binds tighter than the comma (`flat $::('b') = l(), l()` is
    // `flat (($::('b') = l()), l())`). An `@`/`%` symbolic deref keeps the
    // comma-absorbing list-assignment RHS.
    // Where a comma ends the expression (`my $z = @b = 1, 2`, `k => $a.x = 1, 2`)
    // every assignment takes one item.
    let ends_at_comma = super::brace_goal::ends_at_comma();
    let scalar_item_assign = after_item_assign.is_some()
        || ends_at_comma
        || matches!(&expr, Expr::Var(_))
        || matches!(&expr, Expr::SymbolicDeref { sigil, .. } if sigil == "$")
        || matches!(&expr, Expr::IndirectTypeLookup(_));
    let (r, rhs) = if scalar_item_assign {
        // Item assignment (`$x = ...`) binds TIGHTER than the comma operator and
        // therefore tighter than the list-infix operators: `$x = 1 Z 2` is
        // `($x = 1) Z 2`. Parse the RHS at the item level (which still includes
        // the conditional `?? !!`), leaving any trailing `Z`/`X`/`...` for the
        // enclosing list-infix layer.
        super::assign::item_assignment_rhs(r, mode)?
    } else {
        parse_assignment_rhs_mode(r, mode)?
    };

    // Not a target here: the `=` is left to the statement parser, which sees
    // the target without its parentheses. A `.AST` parse keeps the
    // parentheses of a target the statement parser writes through
    // (`(-$x) = 5`), which builds the assignment node from it as written.
    if !crate::rakuast::is_expression_assign_target(&expr) {
        // `$x = %c<a> // %c<b> = 2`, `1 && $s = 2 orelse 3`: a tight logical
        // writes through the operand it answers, and what follows the
        // assignment is not part of it.
        if matches!(
            &expr,
            Expr::Binary {
                op: TokenKind::AndAnd | TokenKind::OrOr | TokenKind::SlashSlash,
                ..
            }
        ) {
            let (r, rhs) = item_expr(after_equals, mode)?;
            return Ok((
                r,
                crate::parser::stmt::assign::written_assignment(expr, rhs),
            ));
        }
        // A value is refused when the assignment runs: `map(* = 5, @a)`.
        // `BEGIN { 1 }` has run and left its value here.
        if matches!(
            expr.peel_spelled(),
            Expr::Literal(_)
                | Expr::LiteralSrc(..)
                | Expr::Host(_)
                | Expr::Whatever
                | Expr::HyperWhatever
        ) || crate::rakuast::is_written_value(&expr)
        {
            let (r, rhs) = item_expr(after_equals, mode)?;
            return Ok((
                r,
                crate::parser::stmt::assign::written_assignment(expr, rhs),
            ));
        }
        // `f(do { $x } = 5, 6)`: what the block answers takes a list, and so does
        // what a parenthesized `?? !!` or block chooses.
        if !ends_at_comma
            && (crate::rakuast::is_block_answer(&expr)
                || matches!(expr, Expr::Grouped(_))
                    && (matches!(expr.peel_parens(), Expr::Ternary { .. })
                        || crate::rakuast::is_block_answer(expr.peel_parens())))
        {
            return Ok((
                r,
                crate::parser::stmt::assign::written_assignment(expr, rhs),
            ));
        }
        // `my $z = do { $x } = 5`, `say -$x = 5`. With a comma or a list infix
        // behind the source the reader of the statement or the parentheses
        // decides whose it is.
        if crate::rakuast::is_callable_lvalue_assign_target(&expr)
            && let Ok((r, rhs)) = item_expr(after_equals, mode)
            && (ends_at_comma || ends_item_assignment(ws(r)?.0))
        {
            return Ok((
                r,
                crate::parser::stmt::assign::written_assignment(expr, rhs),
            ));
        }
        if crate::rakuast::is_callable_lvalue_assign_target(&expr)
            || crate::rakuast::is_item_assign_target(&expr)
        {
            return Ok((rest, expr));
        }
        return Ok((rest, unwrap_grouped_lvalue(expr)));
    }
    // The target as written, parentheses included; a `.AST` parse keeps the
    // assignment in its RakuAST shape (ADR-10723 Stage 2).
    let node = crate::ast::parsed::Assign::written_at(Some(input), expr, rhs);
    Ok((
        r,
        Expr::Ast(Box::new(crate::ast::parsed::ParsedExpr::Assign(node))),
    ))
}

/// Whether nothing at the start of `text`, which stands behind the source of an
/// item assignment, could belong to a list assignment's source.
// Cost: O(1).
fn ends_item_assignment(text: &str) -> bool {
    const LOOSE: [&str; 6] = ["or", "and", "xor", "orelse", "andthen", "notandthen"];
    text.is_empty()
        || text.starts_with([';', ')', ']', '}', '{'])
        || crate::parser::primary::ident::predicates::is_stmt_modifier_ahead(text)
        || LOOSE
            .iter()
            .any(|word| crate::parser::stmt::keyword(word, text).is_some())
}

/// Whether an expression-context `TARGET[INDEX] := v` may bind into `target`:
/// a sigil variable, a pseudo-stash (`Pkg::<@a> := v`, #10546) or the result
/// of a method call (`type.WHO<R> := v` binds into the stash that `.WHO`
/// hands back, as the statement form already does, #15948).
/// A chained subscript (`%h<a><b> := v`) binds into the element its inner
/// subscripts reach, as the statement form does (#18499).
// Cost: O(d), d = chained subscripts.
fn is_bindable_index_target(mut target: &Expr) -> bool {
    while let Expr::Index {
        target: inner,
        index,
        ..
    } = target
    {
        if is_slice_or_whatever_index(index) {
            return false;
        }
        target = inner;
    }
    matches!(
        target,
        Expr::ArrayVar(_)
            | Expr::HashVar(_)
            | Expr::Var(_)
            | Expr::PseudoStash(_)
            | Expr::MethodCall { .. }
    )
}

/// Whether `target[index] := v` is a chained subscript with a comma-list slice
/// at some level (`@s[0][0,1] := ...`, `@s[0,1][0] := ...`) on a bindable
/// root. It parses as an ordinary indexed bind, so the chained store binds
/// each key or raises `X::Bind` in expression context as it does as a
/// statement (#18535). A Whatever index stays with the statement handler.
// Cost: O(d), d = chained subscripts.
fn is_chained_slice_bind_target(target: &Expr, index: &Expr) -> bool {
    let is_slice = |index: &Expr| matches!(index, Expr::ArrayLiteral(_));
    let is_whatever = |index: &Expr| is_slice_or_whatever_index(index) && !is_slice(index);
    if is_whatever(index) {
        return false;
    }
    let mut found = is_slice(index);
    let mut level = target;
    let mut chained = false;
    while let Expr::Index {
        target: inner,
        index,
        ..
    } = level
    {
        if is_whatever(index) {
            return false;
        }
        chained = true;
        found |= is_slice(index);
        level = inner;
    }
    chained
        && found
        && matches!(
            level,
            Expr::ArrayVar(_) | Expr::HashVar(_) | Expr::Var(_) | Expr::PseudoStash(_)
        )
}

/// Whether a subscript names several elements or a Whatever position: a
/// slice bind (`@a[0,1] := 4,5`) and a Whatever-index bind (`@a[*-1] := 42`,
/// illegal) are left to the statement-level handler, which distributes or
/// rejects them.
// Cost: O(1).
fn is_slice_or_whatever_index(index: &Expr) -> bool {
    matches!(
        index,
        Expr::ArrayLiteral(_)
            | Expr::Whatever
            // ADR-0033 Phase 1: a Whatever-index (`@a[*-1] := ...`) is still an
            // un-expanded `WhateverCurry` marker at this (pre-compile) parse-time
            // point, not yet the built `Lambda`/`AnonSubParams` closure below
            // (kept as a belt-and-suspenders match; only reachable pre-ADR-0033).
            | Expr::WhateverCurry(..)
            | Expr::Lambda {
                is_whatever_code: true,
                ..
            }
            | Expr::AnonSubParams {
                is_whatever_code: true,
                ..
            }
    )
}
