use super::*;
use crate::parser::primary::misc::colonpair_expr;

thread_local! {
    /// Depth of `??` then-branches being parsed: rakudo's `$*GOAL` of `'!!'`.
    /// Its `infixstopper` ends the branch at `!!`, so a user `infix:<!!>` in
    /// scope never claims the `!!` that closes the conditional (#20455).
    static TERNARY_GOAL_DEPTH: std::cell::Cell<u32> = const { std::cell::Cell::new(0) };
}

/// Whether a `??` then-branch is being parsed, where `!!` ends the branch.
// Cost: O(1).
pub fn in_ternary_then_branch() -> bool {
    TERNARY_GOAL_DEPTH.with(|d| d.get() > 0)
}

/// Run `parse` as the then-branch of a conditional (see
/// [`in_ternary_then_branch`]).
// Cost: O(1) besides `parse`.
pub fn as_ternary_then_branch<T>(parse: impl FnOnce() -> T) -> T {
    struct Restore(u32);
    impl Drop for Restore {
        fn drop(&mut self) {
            TERNARY_GOAL_DEPTH.with(|d| d.set(self.0));
        }
    }
    let _restore = Restore(TERNARY_GOAL_DEPTH.with(|d| d.replace(d.get() + 1)));
    // A declared prefix looser than the comma takes one item: the comma is
    // too loose for a second part.
    super::brace_goal::with_comma_goal(true, parse)
}

/// How a second part inside an expression of `mode` is parsed: a sequence,
/// which the arguments of a call may be, is too loose for it.
// Cost: O(1).
pub fn then_branch_mode(mode: ExprMode) -> ExprMode {
    match mode {
        ExprMode::NoSequenceNoFeed => ExprMode::ListopArg,
        mode => mode,
    }
}

pub fn is_assignment_expr(expr: &Expr) -> bool {
    match expr {
        Expr::AssignExpr { .. }
        | Expr::CompoundAssign { .. }
        | Expr::IndexAssign { .. }
        | Expr::MultiDimIndexAssign { .. } => true,
        // The same assignments as a `.AST` parse keeps them: those whose
        // lowering is one of the shapes above.
        Expr::Ast(node) => match node.as_ref() {
            crate::ast::parsed::ParsedExpr::Assign(a) => matches!(
                a.target.peel_parens(),
                Expr::Var(_)
                    | Expr::ArrayVar(_)
                    | Expr::HashVar(_)
                    | Expr::BareWord(_)
                    | Expr::Index { .. }
                    | Expr::MultiDimIndex { .. }
            ),
            crate::ast::parsed::ParsedExpr::CompoundAssign(_) => true,
            crate::ast::parsed::ParsedExpr::Supply(_)
            | crate::ast::parsed::ParsedExpr::Lowered { .. }
            | crate::ast::parsed::ParsedExpr::HyperAssign(_)
            | crate::ast::parsed::ParsedExpr::HyperPrefix(_)
            | crate::ast::parsed::ParsedExpr::AtomicVar(_)
            | crate::ast::parsed::ParsedExpr::SubscriptAdverbs(_)
            | crate::ast::parsed::ParsedExpr::ObjectHash(_)
            | crate::ast::parsed::ParsedExpr::WordList(_)
            | crate::ast::parsed::ParsedExpr::WordsAtom(_)
            | crate::ast::parsed::ParsedExpr::InlineSubset(_)
            | crate::ast::parsed::ParsedExpr::ImportedTerm(_) => false,
        },
        _ => false,
    }
}

/// Whether an assignment-like ternary branch used a *tight* operator, i.e. the
/// mutating method call `.=` (`$v .= uc`, `$v.=uc`). `.=` sits at method postfix
/// / dotty-infix precedence, which is much tighter than the conditional `?? !!`,
/// so it is legal inside a ternary branch — unlike `=` and the compound
/// assignments, which are looser and must be parenthesized.
///
/// This used to scan the branch's *source text*, because `$v .= uc` lowered to
/// exactly the same `Expr::AssignExpr` that `$v = $v.uc` produces. It no longer
/// has to: every `.=` lowering now keeps a `.=` compound-assignment marker
/// (`postfix::dot_assign::dot_assign_to_name`), which records the operator in
/// the AST where it belongs.
pub fn assign_operator_is_tight(expr: &Expr) -> bool {
    crate::parser::stmt::assign::is_dotty_assign(expr)
}

/// Skip the sigil + name at the start of an assignment branch's source text
/// (`$x`, `@a`, `%h`, `&c`), returning what follows -- shared by
/// [`assign_operator_is_tight`] (does the operator look like `.=`?) and
/// [`spelled_assign_operator`] (what does the operator actually spell?).
fn skip_lvalue_prefix(src: &str) -> &str {
    let src = src.trim_start();
    let mut chars = src.char_indices();
    let Some((_, sigil)) = chars.next() else {
        return src;
    };
    if !matches!(sigil, '$' | '@' | '%' | '&') {
        return src;
    }
    let mut end = sigil.len_utf8();
    for (idx, ch) in chars {
        if ch.is_alphanumeric() || ch == '_' || ch == '-' || ch == '\'' || ch == ':' {
            end = idx + ch.len_utf8();
        } else {
            break;
        }
    }
    src[end..].trim_start()
}

/// The exact assignment operator spelled in `src` (a ternary branch's source
/// text, starting at its lvalue), for
/// `X::Syntax::ConditionalOperator::PrecedenceTooLoose`'s message/`.operator`
/// attribute -- `raku -e 'my $a=5; $a ?? $a += 1 !! $a'` reports "Precedence
/// of += is too loose...", not a generic "=". Falls back to "=" when no
/// compound-assignment spelling is found there (a plain `=`, or an lvalue
/// this heuristic doesn't recognize -- should not happen for a branch already
/// classified as `Expr::AssignExpr`).
pub fn spelled_assign_operator(src: &str) -> String {
    let after_lvalue = skip_lvalue_prefix(src);
    if let Some((remaining, _op)) = parse_compound_assign_op(after_lvalue) {
        let consumed = after_lvalue.len() - remaining.len();
        return after_lvalue[..consumed].to_string();
    }
    for bind in ["::=", ":="] {
        if after_lvalue.starts_with(bind) {
            return bind.to_string();
        }
    }
    "=".to_string()
}

/// Diagnose why `!!` wasn't found where expected in a ternary branch --
/// rakudo has distinct messages for the common typos/precedence traps: `::`
/// or a bare `:` meant to be `!!`, a colonpair adverb parsed at a precedence
/// looser than the conditional (`1 ?? 3 :foo !! 2`), or the comma list
/// separator (`1 ?? 2,3 !! 4,5`). `residual` is the unconsumed input right
/// where `!!` was expected (already whitespace-skipped); `err`/`remaining_len`
/// are the underlying `parse_tag` failure, used for the generic fallback.
/// Verified against `raku -e '...'` for each named shape.
pub fn ternary_missing_bang_bang_error(
    residual: &str,
    err: PError,
    remaining_len: usize,
) -> PError {
    if residual.starts_with("::") && !residual.starts_with("::=") {
        return conditional_second_part_invalid_error("::").or_at(residual);
    }
    if let Ok((rest, _)) = colonpair_expr(residual) {
        let spelled = &residual[..residual.len() - rest.len()];
        return conditional_precedence_too_loose_error(spelled).or_at(residual);
    }
    if residual.starts_with(':') && !residual.starts_with(":=") {
        return conditional_second_part_invalid_error(":").or_at(residual);
    }
    missing_second_part(residual, err, remaining_len)
}

/// The infix `rest` starts with, where a second part has ended. All that binds
/// tighter than the conditional is part of the second part already, so any
/// infix there is looser.
// Cost: O(l + s), l = length of the operator, s = enclosing parser scopes.
fn too_loose_infix(rest: &str) -> Option<&str> {
    const SYMBOLS: [&str; 15] = [
        "^...^", "^...", "...^", "...", "^…^", "^…", "…^", "…", "::=", ":=", "=>", "==>>", "<<==",
        "==>", "<==",
    ];
    if let Some(symbol) = SYMBOLS.iter().find(|symbol| rest.starts_with(**symbol)) {
        return Some(symbol);
    }
    if rest.starts_with([',', '=']) && !rest.starts_with("==") {
        return Some(&rest[..1]);
    }
    let len = crate::parser::expr::operators::parse_word_logical_op(rest)
        .map(|(_, len)| len)
        .or_else(|| parse_custom_infix_word(rest).map(|(_, len)| len))
        .or_else(|| parse_meta_op(rest).map(|(_, _, len)| len))?;
    Some(&rest[..len])
}

/// The soft error of a `??` with no `!!` at `residual`: another reading of the
/// `??` may still parse, and no other one does when this is what is reported.
// Cost: O(w), w = whitespace `residual` starts with.
fn missing_second_part(residual: &str, err: PError, remaining_len: usize) -> PError {
    let next = residual.trim_start();
    if next.is_empty() || next.starts_with([';', ')', ']', '}']) {
        return PError::expected_at(
            "X::Syntax::Confused: Confused: Found ?? but no !!",
            residual,
        );
    }
    if next.starts_with("::") && !next.starts_with("::=") {
        return conditional_second_part_invalid_error("::").softened(residual);
    }
    if next.starts_with(':')
        && let Ok((rest, _)) = colonpair_expr(next)
    {
        let spelled = &next[..next.len() - rest.len()];
        return conditional_precedence_too_loose_error(spelled).softened(residual);
    }
    if next.starts_with(':') && !next.starts_with(":=") {
        return conditional_second_part_invalid_error(":").softened(residual);
    }
    if let Some(op) = too_loose_infix(next) {
        return conditional_precedence_too_loose_error(op).softened(residual);
    }
    enrich_expected_error(err, "expected '!!' in ternary expression", remaining_len)
}

pub fn comparison_nonassoc_key(op: &TokenKind) -> Option<&'static str> {
    match op {
        TokenKind::LtEqGt => Some("<=>"),
        TokenKind::Ident(name) if name == "leg" => Some("leg"),
        TokenKind::Ident(name) if name == "cmp" => Some("cmp"),
        TokenKind::Ident(name) if name == "coll" => Some("coll"),
        TokenKind::Ident(name) if name == "unicmp" => Some("unicmp"),
        // eqv, before, after are chaining operators (not non-associative)
        _ => None,
    }
}

pub(in crate::parser::expr) fn is_structural_comparison_op(op: ComparisonOp) -> bool {
    // Only truly non-associative operators that return Order (not Bool).
    // eqv, before, after are chaining operators and handled by the
    // regular comparison chaining path.
    matches!(
        op,
        ComparisonOp::Spaceship
            | ComparisonOp::Leg
            | ComparisonOp::Cmp
            | ComparisonOp::Coll
            | ComparisonOp::Unicmp
    )
}

/// Rakudo's category name ("chaining" / "structural infix") for `op` when
/// used as the base of an `OP=` assignment metaoperator, or `None` when `op`
/// is a valid assignment-metaop base. `NotDivisibleBy` (`!%%`) is excluded:
/// rakudo parses a trailing `=` there as the METAOP_NEGATE of the
/// *compound-assignment* operator `%%=` (`!(%%=)`, "Cannot negate %%= because
/// assignment operator operators are not iffy enough") instead of this
/// diffy-base-of-assignment case -- a different, unrelated gap.
pub(in crate::parser::expr) fn diffy_assign_meta_dba(op: ComparisonOp) -> Option<&'static str> {
    if matches!(op, ComparisonOp::NotDivisibleBy) {
        return None;
    }
    Some(if is_structural_comparison_op(op) {
        "structural infix"
    } else {
        "chaining"
    })
}

/// If `op` (spelled at the start of `r`, `len` bytes long) is immediately
/// followed by a bare `=` -- `>==`, `eq=`, `~~=`, `cmp=`, ... -- that is
/// rakudo's rejected `OP=` assignment metaoperator over a diffy comparison
/// operator, diagnosed as `X::Syntax::CannotMeta`
/// (`roast/S03-operators/assign.t` "Can't use diffy >= with the = metaop").
/// A `==` or `=>` continuation is a distinct operator, not this metaop, and
/// is left alone (mirrors the `starts_with('=') && !starts_with("==")`
/// convention used throughout the parser for every other `OP=` form).
pub(in crate::parser::expr) fn reject_diffy_assign_meta(
    op: ComparisonOp,
    r: &str,
    len: usize,
) -> Result<(), PError> {
    let after_op = &r[len..];
    if !after_op.starts_with('=') || after_op.starts_with("==") || after_op.starts_with("=>") {
        return Ok(());
    }
    let Some(dba) = diffy_assign_meta_dba(op) else {
        return Ok(());
    };
    Err(cannot_meta_assign_diffy_error(
        op.source_spelling(),
        dba,
        r.len(),
    ))
}

/// Ternary: expr ?? expr !! expr
pub fn ternary(input: &str) -> PResult<'_, Expr> {
    ternary_mode(input, ExprMode::Full)
}

/// Parse a no-paren callable argument expression.
///
/// This uses the precedence tier just tighter than loose word-logicals
/// (`and`, `or`, `xor`, `orelse`, `andthen`, `notandthen`) so that:
/// - `foo 3 != 3` parses as `foo(3 != 3)`
/// - `isfive 5 and isfive 5` parses as `isfive(5) and isfive(5)`
///
/// Also handles item assignment (`=`, `~=`, `+=`, etc.) within a single
/// argument so that `f $a ~= $b, $c` parses as `f(($a ~= $b), $c)`.
pub fn call_arg_expr(input: &str) -> PResult<'_, Expr> {
    let (rest, expr) = call_arg_item(input)?;
    item_infixes_after(input, rest, expr, &call_arg_item)
}

/// [`call_arg_expr`] without the declared infixes looser than an assignment.
// Cost: O(n), n = length of the argument.
fn call_arg_item(input: &str) -> PResult<'_, Expr> {
    // A loose prefix starts an item-level argument, even in a no-paren
    // listop. `grep so *, @items` must leave the comma for `grep` rather
    // than reading `so` as a term followed by infix `*`.
    if is_loose_not_or_so_prefix(input) {
        return item_expr(input, ExprMode::NoSequenceNoFeed);
    }
    let (rest, expr) = call_arg_ternary_expr(input)?;
    let (r, _) = ws(rest)?;

    // Handle compound assignment operators (+=, ~=, //=, etc.) in call-arg context.
    // The RHS is a single expression (no comma collection) since commas separate
    // function arguments at this level. Item assignment is looser than the
    // conditional `?? !!`, so the RHS parses a ternary too.
    if let Some((after_op, op)) = parse_compound_assign_op(r) {
        let (after_ws, _) = ws(after_op)?;
        if let Some((r2, rhs)) =
            crate::parser::parse_result::matched(call_arg_ternary_expr(after_ws))?
            && let Ok(compound) = crate::parser::stmt::assign::written_compound_assignment(
                expr.clone(),
                op,
                crate::ast::parsed::CompoundMeta::Plain,
                rhs,
            )
        {
            check_self_referential_assign(input, operand_sigil(&expr, input), op)?;
            return Ok((r2, crate::parser::expr::wrap_finished_expr(compound)));
        }
    }
    if let Some((after_op, spelling)) = crate::parser::stmt::assign::parse_set_compound_assign_op(r)
    {
        let (after_ws, _) = ws(after_op)?;
        if let Some((r2, rhs)) =
            crate::parser::parse_result::matched(call_arg_ternary_expr(after_ws))?
        {
            let compound = crate::parser::stmt::assign::written_set_assignment(expr, spelling, rhs);
            return Ok((r2, crate::parser::expr::wrap_finished_expr(compound)));
        }
    }

    // `f $x [+]= 3`.
    let mode = ExprMode::NoSequenceNoFeed;
    if let Some((r2, compound)) =
        super::assign::bracketed_assignment(&expr, r, mode, |s, _| call_arg_ternary_expr(s))?
    {
        return Ok((r2, crate::parser::expr::wrap_finished_expr(compound)));
    }
    if let Some((r2, compound)) =
        super::assign::routine_assignment(&expr, r, mode, call_arg_ternary_expr)?
    {
        return Ok((r2, crate::parser::expr::wrap_finished_expr(compound)));
    }

    // `say $c ⚛+= 1`: the atomic update is an item assignment too (#23182).
    if let Some((after_op, negate)) = crate::parser::stmt::assign::strip_atomic_compound_assign(r) {
        let (after_ws, _) = ws(after_op)?;
        if let Some((r2, rhs)) =
            crate::parser::parse_result::matched(call_arg_ternary_expr(after_ws))?
        {
            return Ok((
                r2,
                crate::parser::stmt::assign::atomic_compound_call(expr, rhs, negate),
            ));
        }
    }

    // `f $a := 1, 2`: a bind is looser than the comma, so its value is the
    // rest of the list.
    if let Some(source) = r.strip_prefix(":=") {
        let name = match &expr {
            // `say(term := 2)`: the scope check refuses it by name.
            Expr::BareWord(name) => Some(crate::term_names::bareword_target_key(name)),
            Expr::Var(name) => Some(name.clone()),
            Expr::ArrayVar(name) => Some(format!("@{name}")),
            Expr::HashVar(name) => Some(format!("%{name}")),
            _ => None,
        };
        let (after_ws, _) = ws(source)?;
        if let Some(name) = name
            && let Ok((r2, rhs)) =
                crate::parser::stmt::assign::parse_comma_or_expr_no_word_logical(after_ws)
        {
            let bind = Expr::AssignExpr {
                name,
                expr: Box::new(rhs),
                is_bind: true,
            };
            return Ok((r2, bind));
        }
        if let Expr::Index {
            target,
            index,
            is_positional,
            spelling,
        } = &expr
            && let Ok((r2, rhs)) =
                crate::parser::stmt::assign::parse_comma_or_expr_no_word_logical(after_ws)
        {
            return Ok((
                r2,
                crate::parser::index_bind_expr(
                    target.clone(),
                    index.clone(),
                    *is_positional,
                    *spelling,
                    rhs,
                ),
            ));
        }
    }

    // Handle simple assignment (=) in call-arg context.
    let r = crate::parser::stmt::assign::plain_assign_at(r);
    if r.starts_with('=') && !r.starts_with("==") && !r.starts_with("=>") {
        let r_eq = &r[1..];
        let (r_eq, _) = ws(r_eq)?;
        if let Ok((r2, rhs)) = call_arg_ternary_expr(r_eq) {
            return Ok((
                r2,
                crate::parser::stmt::assign::written_assignment(expr, rhs),
            ));
        }
    }

    Ok((rest, expr))
}

/// Parse a single call argument at *conditional* (`?? !!`) precedence: an
/// `or_or` expression optionally followed by a ternary. The comma operator
/// separates arguments at a looser level, so `f $cond ?? $a !! $b` binds the
/// ternary inside the argument (matching Raku) rather than wrapping the whole
/// call as `(f $cond) ?? $a !! $b`.
pub fn call_arg_ternary_expr(input: &str) -> PResult<'_, Expr> {
    call_arg_ternary(input, ExprMode::NoSequenceNoFeed)
}

// Cost: O(n), n = length of the argument.
fn call_arg_ternary(input: &str, mode: ExprMode) -> PResult<'_, Expr> {
    use super::operator_adverb::{give_to_operator, reject_in_else, reject_in_then};
    let (rest, cond) = conditional_operand(input, mode)?;
    let cond = give_to_operator(input, rest, cond)?;
    super::term_adverb::refuse_behind_term(input, rest, &cond)?;
    let (r, _) = ws(rest)?;
    let Ok((r, _)) = ternary_question(r) else {
        return Ok((rest, cond));
    };
    let (r, _) = ws(r)?;
    let then_src = r;
    let (r, then_expr) = as_ternary_then_branch(|| call_arg_ternary(r, then_branch_mode(mode)))
        .map_err(|err| {
            let err = super::term_adverb::of_second_part(r, err);
            enrich_expected_error(err, "expected then-expression after '??'", r.len())
        })?;
    reject_in_then(then_src, r, &then_expr)?;
    let then_text = &then_src[..then_src.len() - r.len()];
    let (r, _) = ws(r)?;
    let (r, _) = ternary_bang(r).map_err(|err| missing_second_part(r, err, r.len()))?;
    let (r, _) = ws(r)?;
    let else_src = r;
    let (r, else_expr) = call_arg_ternary(r, mode).map_err(|err| {
        let err = super::term_adverb::of_conditional(then_text, else_src, err);
        enrich_expected_error(err, "expected else-expression after '!!'", r.len())
    })?;
    reject_in_else(then_text, else_src, r, &else_expr)?;
    Ok((
        r,
        Expr::Ternary {
            cond: Box::new(cond),
            then_expr: Box::new(then_expr),
            else_expr: Box::new(else_expr),
        },
    ))
}

/// Parse a ternary-level expression that does NOT consume a trailing simple or
/// compound assignment (`=`, `+=`, ...). Used for signature `where` constraints,
/// where a following `=` introduces the parameter default rather than an
/// assignment to the constraint expression. `ternary_mode` cannot be reused here
/// because its no-`??` fallback (`list_infix_top`) includes assignment, which would
/// swallow the default value (e.g. `$x where Int = 9`).
pub fn ternary_no_assign(input: &str) -> PResult<'_, Expr> {
    ternary_no_assign_mode(input, ExprMode::Full)
}

/// [`ternary_no_assign`] at an explicit [`ExprMode`] -- what a conditional's own
/// ELSE branch is parsed with, so a trailing assignment stays for
/// [`ternary_trailing_assignment`] instead of nesting inside that branch.
pub fn ternary_no_assign_mode(input: &str, mode: ExprMode) -> PResult<'_, Expr> {
    super::logic::word_logical_chain(input, mode, conditional_no_assign)
}

/// One operand of [`ternary_no_assign_mode`]: a conditional, or what is tighter.
pub fn conditional_no_assign(input: &str, mode: ExprMode) -> PResult<'_, Expr> {
    let (rest, cond) = not_expr_mode(input, mode)?;
    let (rest_ws, _) = ws(rest)?;
    if ternary_question(rest_ws).is_ok() {
        // A conditional constraint: the full ternary parser is safe because a
        // top-level `=` only appears after the complete `?? !!` expression.
        return conditional_mode(input, mode);
    }
    Ok((rest, cond))
}

/// Apply a trailing item-assignment to a COMPLETE conditional, which the
/// conditional itself becomes the lvalue of.
///
/// `?? !!` sits at *item assignment* precedence and is right-associative, so an
/// assignment written after the else branch does not nest inside that branch --
/// it takes the whole conditional as its lvalue. `raku -e 'my $x=5; my $y=7;
/// 1 ?? $y !! $x = 3; say "$x $y"'` prints `5 3`: the THEN branch was written,
/// so the parse is `(1 ?? $y !! $x) = 3`, never `1 ?? $y !! ($x = 3)`. Every
/// compound spelling behaves the same (`+=`, `//=`, `min=`, ...), and
/// `build_compound_assign_expr` already knows how to push one into both
/// branches of a ternary lvalue so only the selected branch is written and the
/// right-hand side is evaluated once.
///
/// Only an assignment BETWEEN `??` and `!!` is the
/// `X::Syntax::ConditionalOperator::PrecedenceTooLoose` error rakudo reports;
/// the callers keep that guard on the then-branch.
///
/// `after_ternary` is the unconsumed input right after the else branch (not yet
/// whitespace-skipped). Returns `None`, consuming nothing, when no assignment
/// operator follows.
pub fn ternary_trailing_assignment<'a>(
    after_ternary: &'a str,
    ternary_expr: &Expr,
    mode: ExprMode,
) -> Result<Option<(&'a str, Expr)>, PError> {
    let (r, _) = ws(after_ternary)?;
    // Compound spellings first, so `//=` is not read as a bare `=` with a `//`
    // glued to the else branch.
    if let Some((after_op, op)) = parse_compound_assign_op(r) {
        let (rhs_in, _) = ws(after_op)?;
        let (r2, rhs) = conditional_mode(rhs_in, mode).map_err(|err| {
            enrich_expected_error(
                err,
                "expected value after compound assignment",
                rhs_in.len(),
            )
        })?;
        let assigned = crate::parser::stmt::assign::written_compound_assignment(
            ternary_expr.clone(),
            op,
            crate::ast::parsed::CompoundMeta::Plain,
            rhs,
        )?;
        return Ok(Some((r2, assigned)));
    }
    let r = crate::parser::stmt::assign::plain_assign_at(r);
    if r.starts_with('=')
        && !r.starts_with("==")
        && !r.starts_with("=>")
        && !r.starts_with("=:=")
        && !r.starts_with("=~=")
    {
        let (rhs_in, _) = ws(&r[1..])?;
        let (r2, rhs) = conditional_mode(rhs_in, mode)
            .map_err(|err| enrich_expected_error(err, "expected value after '='", rhs_in.len()))?;
        // The conditional is the target: its chosen branch is written.
        return Ok(Some((
            r2,
            crate::parser::stmt::assign::written_assignment(ternary_expr.clone(), rhs),
        )));
    }
    Ok(None)
}

/// Whether the bareword `name` is a term of its own, not the head of a listop
/// call: `self`, a type (`Int`, `Int:D`), an enum value, a constant or a
/// sigilless term, declared here or imported.
// Cost: O(1) lookups, plus O(n), n = bytes of `name`.
pub(super) fn is_complete_term_name(name: &str) -> bool {
    use crate::parser::stmt::simple;
    let name = [":D", ":U", ":_"]
        .iter()
        .find_map(|smiley| name.strip_suffix(smiley))
        .unwrap_or(name);
    name == "self"
        || name.contains("::")
        || crate::known_types::is_known_type_constraint(name)
        || crate::builtin_enum_consts::is_variant(name)
        || crate::known_types::is_builtin_constant_term(name)
        || simple::is_user_declared_type(name)
        || simple::is_user_declared_value_term(name)
        || simple::is_user_declared_enum_value(name)
        // A `constant` a `use`d module exports is filed under
        // `imported_value_terms`, a different registry from the local
        // `my \foo` one, so both have to be asked.
        || simple::is_imported_value_term(name)
}

/// Conditionals (`?? !!`) and the loose word-logicals between them.
pub fn ternary_mode(input: &str, mode: ExprMode) -> PResult<'_, Expr> {
    super::logic::word_logical_chain(input, mode, conditional_mode)
}

/// One conditional (`?? !!`), or what is tighter, without the word-logicals.
pub fn conditional_mode(input: &str, mode: ExprMode) -> PResult<'_, Expr> {
    let (rest, cond) = not_expr_mode(input, mode)?;
    let (rest_ws, _) = ws(rest)?;
    if let Ok((input, _)) = ternary_question(rest_ws) {
        let (input, _) = ws(input)?;
        // Source text of the then-branch, kept so the too-loose guard below can
        // tell which assignment operator produced an `Expr::AssignExpr` (see
        // `assign_operator_is_tight`).
        let then_src = input;
        // Parse then-expr at ternary precedence (stops before `!!`)
        let (input, then_expr) = if mode == ExprMode::Full {
            as_ternary_then_branch(|| {
                super::list_infix_top::item_expr(input, then_branch_mode(mode))
            })
            .map_err(|err| {
                let err = super::term_adverb::of_second_part(then_src, err);
                enrich_expected_error(err, "expected then-expression after '??'", input.len())
            })?
        } else {
            as_ternary_then_branch(|| {
                super::list_infix_top::item_expr(input, then_branch_mode(mode))
            })
            .map_err(|err| super::term_adverb::of_second_part(then_src, err))?
        };
        let then_end = input;
        super::operator_adverb::reject_in_then(then_src, then_end, &then_expr)?;
        if mode == ExprMode::Full
            && let Expr::BareWord(name) = &then_expr
            && !is_complete_term_name(name)
        {
            // A bare identifier in then-position is usually the head of a listop
            // call (`?? is-deeply $x, $y !! ...`) whose comma args were not yet
            // consumed -- including the case where the listop gobbles the `!!`
            // (`1 ?? rt123115 !! 3` => X::Syntax::ConditionalOperator::
            // SecondPartGobbled). Erroring lets the caller retry/report it. A
            // bareword that names a known TYPE, though, is a complete
            // then-expression -- a type object in `1 ?? Int !! Str`, a native
            // type in `ptrsize == 4 ?? uint32 !! uint64`, or a user-declared
            // class/role/grammar/enum in `self.DEFINITE ?? Target !! Target.new`
            // -- so types are excluded from this guard above and accepted.
            // Likewise a sigilless term (`my \foo = …`; `1 ?? foo !! bar`, from
            // Astro::Utils) is a complete nullary term, not a listop head.
            //
            // Only diagnose the typed SecondPartGobbled when the bareword ends
            // cleanly (residual is whitespace or end-of-input): `1 ?? b !! 2`
            // gobbles regardless of whether `b` is declared. But `1 ?? b\n !!
            // 2` (a LITERAL backslash-n, not a newline -- the roast source
            // deliberately writes it inside a single-quoted EVAL string) has a
            // `\` glued directly onto `b` with no separating whitespace, which
            // rakudo reports as the generic "Bogus code found before the !!"
            // (`X::Syntax::Confused`) instead -- the soft fallback below.
            if input.is_empty() || input.starts_with(char::is_whitespace) {
                return Err(conditional_second_part_gobbled_error());
            }
            return Err(PError::expected("expected '!!' in ternary expression"));
        }
        let (input, _) = ws(input)?;
        let (input, _) = if mode == ExprMode::Full {
            ternary_bang(input)
                .map_err(|err| ternary_missing_bang_bang_error(input, err, input.len()))?
        } else {
            ternary_bang(input).map_err(|err| missing_second_part(input, err, input.len()))?
        };
        let (input, _) = ws(input)?;
        // Parse the else-expr WITHOUT absorbing a trailing assignment: `?? !!`
        // sits at item-assignment precedence and is right-associative, so
        // `cond ?? t !! lhs = rhs` parses as `(cond ?? t !! lhs) = rhs` (an
        // lvalue-ternary assignment), not as an assignment nested inside the
        // else-branch. Parsing the else-branch no-assign leaves the operator
        // for the trailing handler below.
        //
        // The two call-argument modes are the exception: they disable the
        // item-assignment layer wholesale (`assign_not_expr_mode`), because a
        // listop's own comma-list machinery owns that boundary. They therefore
        // neither parse the branch no-assign nor claim the trailing operator.
        let handles_trailing_assign =
            !matches!(mode, ExprMode::NoSequenceNoFeed | ExprMode::ListopArg);
        let else_src = input;
        let then_text = &then_src[..then_src.len() - then_end.len()];
        let (input, else_expr) = if handles_trailing_assign {
            conditional_no_assign(input, mode).map_err(|err| {
                let err = super::term_adverb::of_conditional(then_text, else_src, err);
                enrich_expected_error(err, "expected else-expression after '!!'", input.len())
            })?
        } else {
            conditional_mode(input, mode)
                .map_err(|err| super::term_adverb::of_conditional(then_text, else_src, err))?
        };
        super::operator_adverb::reject_in_else(then_text, else_src, input, &else_expr)?;
        // A then-branch assignment is a genuine error (the `=` would sit between
        // `??` and `!!`); raku rejects it too. In non-Full modes the else-branch
        // may still have greedily taken an assignment, which is likewise too loose.
        // Only the LOOSE assignment operators count: `.=` is a mutating method
        // call at method-postfix precedence (operators.rakudoc "Method call" /
        // "Dotty infix"), far tighter than `?? !!`, so `1 ?? $v .= uc !! 9` is
        // legal and must not be rejected.
        if is_assignment_expr(&then_expr) && !assign_operator_is_tight(&then_expr) {
            return Err(
                conditional_precedence_too_loose_error(&spelled_assign_operator(then_src))
                    .softened(then_end),
            );
        }
        if is_assignment_expr(&else_expr) && !assign_operator_is_tight(&else_expr) {
            return Err(conditional_precedence_too_loose_error(
                &spelled_assign_operator(else_src),
            ));
        }
        crate::parser::primary::sunk_spans::note_branches((then_src, then_end), (else_src, input));
        let ternary_expr = Expr::Ternary {
            cond: Box::new(cond),
            then_expr: Box::new(then_expr),
            else_expr: Box::new(else_expr),
        };
        // A trailing assignment binds the whole ternary as an lvalue:
        // `cond ?? $a !! $b = rhs` is `(cond ?? $a !! $b) = rhs`, and likewise
        // for every compound spelling (see `ternary_trailing_assignment`).
        if handles_trailing_assign
            && let Some((input2, assigned)) =
                ternary_trailing_assignment(input, &ternary_expr, mode)?
        {
            return Ok((input2, assigned));
        }
        return Ok((input, ternary_expr));
    }
    // No ternary operator. When the operand ends here, the list-infix level
    // below (assignment, list infix, feeds) would read the same text to the
    // same tree a second time (#22586).
    if no_looser_operator_at(rest_ws) || parse_word_logical_op(rest_ws).is_some() {
        return Ok((rest, cond));
    }
    list_infix_top(input, mode)
}

/// Whether the text after a ternary-free operand ends the expression, so the
/// list-infix re-parse (assignment, list infix, feeds) can add nothing.
// Cost: O(1).
fn no_looser_operator_at(rest: &str) -> bool {
    matches!(
        rest.as_bytes().first(),
        None | Some(b';' | b'}' | b')' | b']')
    )
}

/// The `??` of a conditional, or its Unicode spelling `⁇`.
// Cost: O(1).
pub(in crate::parser) fn ternary_question(input: &str) -> PResult<'_, &str> {
    parse_tag(input, "??").or_else(|_| parse_tag(input, "\u{2047}"))
}

/// The `!!` of a conditional, or its Unicode spelling `‼`.
// Cost: O(1).
pub(in crate::parser) fn ternary_bang(input: &str) -> PResult<'_, &str> {
    parse_tag(input, "!!").or_else(|_| parse_tag(input, "\u{203C}"))
}
