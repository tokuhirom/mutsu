//! WhateverCode detection and inspection helpers.
//!
//! Pure, read-only predicates over the `Expr` tree used to decide whether an
//! expression should be wrapped into an `Expr::WhateverCurry` priming-scope
//! marker (ADR-0033) and, once decided, whether an operand already carries
//! one. This module owns the priming-*scope* decision — deciding whether the
//! actual closure gets built is `crate::whatever_curry::build_closure`,
//! invoked later by the compiler.

use crate::ast::Expr;
use crate::token_kind::TokenKind;

/// True when an extra layer of parentheses has frozen a bare `*` (or `**`)
/// into a plain `Whatever` *value*, so it is no longer a priming point.
///
/// `(*).abs` is a `WhateverCode` in raku while `((*)).abs` calls `.abs` on the
/// literal `Whatever` and throws, and `((*.flip)).assuming(42)` calls `.assuming`
/// on a finished `WhateverCode` rather than growing the curry. The parser
/// records every parenthesization, so the two spellings differ by exactly one
/// `Grouped` layer and the distinction is read off the AST rather than by
/// rescanning the source text for a balanced paren group.
pub fn is_frozen_whatever(expr: &Expr) -> bool {
    let Expr::Grouped(inner) = expr else {
        return false;
    };
    matches!(inner.as_ref(), Expr::Grouped(_))
        && matches!(
            inner.peel_parens(),
            Expr::Whatever | Expr::WhateverArg | Expr::HyperWhatever | Expr::WhateverCurry(..)
        )
}

/// True when `expr` **is** a Whatever operand (`*` / `**`), as opposed to one
/// that merely *contains* one. Parenthesization is transparent here — `(*)` is
/// the same operand as `*` — except for the frozen spelling `((*))`, which is a
/// plain value and therefore not an operand that primes.
pub fn is_whatever_operand(expr: &Expr) -> bool {
    !is_frozen_whatever(expr)
        && matches!(
            expr.peel_parens(),
            Expr::Whatever | Expr::WhateverArg | Expr::HyperWhatever
        )
}

/// The pseudo-methods that never prime: on `*` they answer for the Whatever
/// itself (`*.WHAT` is `(Whatever)`, `*.REPR` is `P6opaque`), and after a
/// priming chain they answer for the finished WhateverCode (`*.abs.WHAT` is
/// `(WhateverCode)`). `.WHICH` and `.WHY` DO prime (`*.WHICH` is a
/// WhateverCode); verified against rakudo (#18514).
// Cost: O(1).
pub fn is_non_currying_method(name: &str) -> bool {
    matches!(
        name,
        "WHAT" | "WHO" | "HOW" | "WHERE" | "DEFINITE" | "VAR" | "REPR"
    )
}

/// The target of a non-currying pseudo-method call `.name`: a priming chain
/// before it (`*.abs` in `*.abs.WHAT`) is finished into its WhateverCode
/// first, so the pseudo-method applies to that code object (#18514).
// Cost: O(n), n = the size of `target` (the Whatever scan).
pub fn prime_before_non_currying(target: Expr, name: &str) -> Expr {
    if is_non_currying_method(name) && should_wrap_whatevercode(&target) {
        Expr::curry(target)
    } else {
        target
    }
}

pub fn should_wrap_whatevercode(expr: &Expr) -> bool {
    // An operand that IS a `*` / `**` does not curry: it is the Whatever value
    // itself. `is_whatever_operand` looks through parenthesization, so `(**)` is
    // the same value as `**`.
    if !contains_whatever(expr) || is_whatever_operand(expr) {
        return false;
    }
    if contains_xx_with_bare_whatever(expr) {
        return false;
    }
    // Parentheses group; every shape decision below is about what they hold.
    match expr.peel_parens() {
        // SmartMatch: Whatever on RHS is handled at runtime (autoprime).
        // LHS compound Whatever curries (e.g. `*.abs ~~ Code`), but bare
        // `* ~~ Type` currying is handled in the precedence parser where we can
        // distinguish a true bare * operand from a parenthesized ((*)).
        Expr::Binary {
            op: TokenKind::SmartMatch,
            ..
        } => false,
        // BangTilde (!~~): bare * on LHS SHOULD curry (e.g. `* !~~ Int`), because
        // `!~~` is not Whatever-aware in Raku.
        Expr::Binary {
            op: TokenKind::BangTilde,
            left,
            ..
        } => contains_whatever(left),
        Expr::Binary {
            op: TokenKind::Ident(name),
            ..
        } if name == "o" => false,
        // `*(args)` invokes a *bare* Whatever value — it does not curry. Whatever
        // has no `CALL-ME`, so this dies at runtime (X::Method::NotFound). Only a
        // CallOn on a *compound* curry target (`*[0](...)`, `*.foo(...)`) wraps the
        // target into a WhateverCode and invokes it (handled by the target-wrap arm
        // in `expression`). Keep the bare-target CallOn unwrapped here.
        Expr::CallOn { target, .. }
            if is_whatever(target) || matches!(target.as_ref(), Expr::HyperWhatever) =>
        {
            false
        }
        // List replication `xx` does not Whatever-curry a *bare* `*` operand: a
        // standalone `*` is the Whatever value, repeated literally. `* xx 2` is
        // `(*, *)`; `1 xx *` is the infinite-repeat form. Neither wraps into a
        // WhateverCode. (A compound operand like `(*+1) xx 2` is already wrapped at
        // the parenthesis, so its `left` is a Lambda, not a bare Whatever. String
        // replication (`* x 2`, `"a" x *`) curries like any other infix.) The
        // other operand still may: `* xx * - 1` repeats a `*`.
        Expr::Binary {
            op: TokenKind::Ident(name),
            left,
            right,
            form,
        } if name == "xx"
            && *form != crate::ast::BinaryForm::Sequential
            && is_literal_repetition(left, right) =>
        {
            false
        }
        _ => true,
    }
}

/// Whether `left xx right` repeats a bare `*`, or repeats without end
/// (`1 xx *`), and nothing in the other operand primes it.
// Cost: O(n), n = size of the operands' curry spine.
fn is_literal_repetition(left: &Expr, right: &Expr) -> bool {
    let primes = |operand: &Expr| {
        !is_whatever(operand)
            && (matches!(operand, Expr::WhateverCurry(..)) || contains_whatever(operand))
    };
    (is_whatever(left) || is_whatever(right)) && !primes(left) && !primes(right)
}

/// Whether a non-bareword `=>` pair with these operands should Whatever-curry
/// into a `WhateverCode`.
///
/// Raku's `=>` participates in Whatever-currying for **non-bareword** keys: when
/// either operand is (or contains) a currying `*`, the whole pair becomes a
/// `WhateverCode` that yields the `Pair` when called. So `* => *`, `"k" => *`,
/// `5 => *`, `* => 5`, `"x" ~ * => *` and `"k" => (* + 1)` are all
/// `WhateverCode`, while `* xx 3 => 1` (the `xx` operand opts out) and
/// `"k" => 5` stay plain `Pair`s.
///
/// This is decided at the `=>` construction site — not in `contains_whatever` —
/// because a colonpair (`:as(*)`) and a string-keyed `=>` pair (`"as" => *`)
/// share the same inner `Binary{FatArrow, Literal(Str), …}` AST and are only
/// distinguishable by their caller. `contains_whatever` keeps the colonpair
/// exemption (a bare `Binary{FatArrow}` with a string-literal LHS stays a
/// literal `Pair`); the currying `=>` form routes through here instead. Bareword
/// keys (`a => *`, a named-argument `Pair`) never reach this — the caller gates
/// on `is_bareword` first.
pub fn fat_arrow_curries(left: &Expr, right: &Expr) -> bool {
    fn operand_curries(e: &Expr) -> bool {
        // A bare `*` or an already-planted `(* …)` curry does not wrap when it
        // stands alone (that is why `should_wrap_whatevercode` excludes them),
        // but as a `=>` operand it does make the pair curry. Everything else
        // defers to the shared `should_wrap_whatevercode` opt-out logic (so `xx`,
        // `o`, smartmatch etc. still suppress currying).
        is_whatever(e) || is_wrapped_whatevercode(e) || should_wrap_whatevercode(e)
    }
    operand_curries(left) || operand_curries(right)
}

// ast-walkers: allow -- visits only the operands that curry; that list is the semantics
pub fn contains_xx_with_bare_whatever(expr: &Expr) -> bool {
    match expr.peel_parens() {
        Expr::Binary {
            left,
            op: TokenKind::Ident(name),
            right,
            form,
        } => {
            // `xx` with a *bare* `*` on either side is a literal repetition of the
            // Whatever value (`* xx 2` → `(*, *)`, `1 xx *` → infinite), not a curry
            // point — so an enclosing postfix (`(* xx 3).elems`) must not wrap the
            // whole chain into a WhateverCode either. (String
            // replication curries on both sides.)
            // Under `S` both operands prime (`1 Sxx *`).
            (name == "xx"
                && *form != crate::ast::BinaryForm::Sequential
                && is_literal_repetition(left, right))
                || contains_xx_with_bare_whatever(left)
                || contains_xx_with_bare_whatever(right)
        }
        Expr::Unary { expr, .. } => contains_xx_with_bare_whatever(expr),
        // `(1 xx *) Z <a b>`: a meta operator's operands are curry-spine
        // positions too, so the infinite repeat inside them stays a repeat.
        Expr::MetaOp { left, right, .. } | Expr::HyperOp { left, right, .. } => {
            contains_xx_with_bare_whatever(left) || contains_xx_with_bare_whatever(right)
        }
        // Follow only the curry spine (the operand positions `contains_whatever`
        // follows): a method/call/subscript *argument* is its own expression, so
        // a `1 xx *` there (`*.push(1 xx *)`) does not stop the target currying.
        Expr::MethodCall { target, .. }
        | Expr::HyperMethodCall { target, .. }
        | Expr::Index { target, .. }
        | Expr::CallOn { target, .. } => contains_xx_with_bare_whatever(target),
        Expr::ChainedCompare { operands, .. } => {
            operands.iter().any(contains_xx_with_bare_whatever)
        }
        _ => false,
    }
}

/// True for a bare `*` leaf — either a `Whatever` *value* or a `WhateverArg`
/// *priming argument* (ADR-0033 Phase 2). Outside `src/rakuast/`, the two are
/// deliberately indistinguishable: every scope/arity predicate built on this
/// helper must keep computing exactly what it computes today regardless of
/// which leaf the classifier in `src/whatever_curry/mark.rs` produced.
pub fn is_whatever(expr: &Expr) -> bool {
    // `(*)` is a bare `*` for every purpose that asks this — the parentheses
    // group, they do not build a value of their own. A *second* layer freezes
    // it into a plain `Whatever` value instead (`is_frozen_whatever`), which is
    // not a priming point and therefore not this.
    !is_frozen_whatever(expr) && matches!(expr.peel_parens(), Expr::Whatever | Expr::WhateverArg)
}

/// True when `expr` is an already-planted WhateverCurry marker (produced by a
/// parenthesized curry such as `(* - 1)`). Such a marker is opaque as a
/// *value* (e.g. when passed as an argument or stored in a variable), but when
/// it appears as an *operand* of a further operator/method in the same
/// expression, Raku composes it into a new, larger WhateverCode (`(* - 1) -
/// 1`, `(^*).roll`, `1 +< (* - 1)`). The currying machinery (`count_whatever` /
/// `replace_whatever_*` in `crate::whatever_curry`) already knows how to
/// inline such a marker; this helper lets the composing operand positions
/// detect it.
fn is_wrapped_whatevercode(expr: &Expr) -> bool {
    // `(* - 1) - 1` composes the inner `WhateverCode` into a larger one, but
    // `((* - 1))` is frozen: an extra layer of parentheses finishes the closure
    // instead of offering it as an operand.
    !is_frozen_whatever(expr) && matches!(expr.peel_parens(), Expr::WhateverCurry(..))
}

/// True when `expr` is a parenthesized bare `*` (`(*)`, `(**)`). As the
/// operand of an infix or prefix operator it is the `Whatever` *value*, not a
/// priming point: rakudo's `(*) + 1` adds a `Whatever` (and dies) while
/// `* + 1` curries (#18698). A method call or subscript target still primes
/// through one layer (`(*).abs`, `(*)[0]` are WhateverCodes), so only the
/// operator operand checks of [`contains_whatever`] consult this.
// Cost: O(d), d = the parenthesization depth.
fn is_grouped_bare_whatever(expr: &Expr) -> bool {
    matches!(expr, Expr::Grouped(_))
        && matches!(
            expr.peel_parens(),
            Expr::Whatever | Expr::WhateverArg | Expr::HyperWhatever
        )
}

/// Whether the source `rhs` of `OP=` primes the whole assignment: `$a += *` is
/// a WhateverCode, while a thunky operator keeps its source to itself
/// (`$a //= *` stores the `*`). `op` is the operator with or without its `=`.
// Cost: O(n), n = nodes of `rhs`.
pub fn compound_source_primes(op: &str, rhs: &Expr) -> bool {
    use crate::rakuast::compound::op::CompoundAssignOp;
    let name = op.strip_suffix('=').unwrap_or(op);
    if CompoundAssignOp::from_op_name(name).is_some_and(CompoundAssignOp::is_thunky) {
        return false;
    }
    (!is_grouped_bare_whatever(rhs) && contains_whatever(rhs)) || is_wrapped_whatevercode(rhs)
}

// ast-walkers: allow -- visits only the operands that curry; that list is the semantics
pub fn contains_whatever(expr: &Expr) -> bool {
    match expr {
        // A frozen `((*))` is a plain value; nothing above it primes.
        e if is_frozen_whatever(e) => false,
        // Parentheses group, they do not hide a `*` from its priming scope.
        Expr::Grouped(inner) => contains_whatever(inner),
        // `OP=` is a metaoperator: unlike a plain assignment RHS, its RHS is
        // an operand that can prime the complete read-modify-write expression.
        // The source marker is retained for RakuAST; closure construction later
        // rebuilds its execution expansion from this RHS.
        // A thunky operator (`//=`) is no operand's priming scope: its RHS is
        // a scope of its own, as in `$a // *`.
        //
        // `* R= $x` is an ordinary infix: either operand primes it.
        Expr::CompoundAssign {
            target, op, rhs, ..
        } if crate::rakuast::compound::expansion::reversed_assign_base(op).is_some() => {
            contains_whatever(target) || contains_whatever(rhs)
        }
        Expr::CompoundAssign {
            target, op, rhs, ..
        } => {
            // A bare `*` target keeps its own one-parameter expansion
            // (`build_compound_assign_expr`); only a compound one (`*.name`,
            // `*[0]`) primes the expression.
            (!is_whatever(target) && contains_whatever(target)) || compound_source_primes(op, rhs)
        }
        e if is_whatever(e) || matches!(e, Expr::HyperWhatever) => true,
        // Thunk barriers (`&&`, `||`, `//`, `and`, `or`, `andthen`, `orelse`,
        // `notandthen`, and the ternary) are **opaque** to the enclosing
        // priming scope: each operand is a thunk, hence a priming scope of its
        // own, planted by `crate::whatever_curry::plant`. A `*` below a barrier
        // therefore neither creates nor enlarges any scope above it — which is
        // exactly why `(* > 3 && * < 8)` is two arity-1 `WhateverCode`s (rakudo:
        // `.arity` 1, `(5)` True) rather than one arity-2 closure, and why
        // `((* > 3 && * < 8) + *)` is a single arity-1 closure. ADR-0033 Phase 4.
        e if crate::whatever_curry::is_thunk_barrier(e) => false,
        // Don't treat bare * inside range/sequence operators as WhateverCode.
        // `1..*` is a Range, but `1..*-1` is a WhateverCode.
        // If an endpoint contains a non-bare Whatever (e.g. `*-1`), the whole
        // range should become a WhateverCode.
        Expr::Binary {
            op:
                TokenKind::DotDot
                | TokenKind::DotDotCaret
                | TokenKind::CaretDotDot
                | TokenKind::CaretDotDotCaret,
            left,
            right,
            form,
        } if *form != crate::ast::BinaryForm::Sequential => {
            fn endpoint_has_compound_whatever(e: &Expr) -> bool {
                contains_whatever(e) && !is_whatever(e)
            }
            // A parenthesized WhateverCode endpoint composes too:
            // `^(*-1)` / `1..(*-1)` are WhateverCodes, as in rakudo.
            endpoint_has_compound_whatever(left)
                || endpoint_has_compound_whatever(right)
                || is_wrapped_whatevercode(left)
                || is_wrapped_whatevercode(right)
        }
        Expr::Binary {
            op: TokenKind::DotDotDot | TokenKind::DotDotDotCaret,
            ..
        } => false,
        // SmartMatch/BangTilde: Whatever on the RHS is handled at runtime
        // (autoprime to WhateverCode). Only check LHS for Whatever.
        Expr::Binary {
            op: TokenKind::SmartMatch | TokenKind::BangTilde,
            left,
            ..
        } => !is_grouped_bare_whatever(left) && contains_whatever(left),
        // Named FatArrow pairs (colonpairs): `:as(*)` produces `"as" => *` which should
        // be Pair("as", Whatever), NOT a WhateverCode.  When the left side is a string
        // literal, skip WhateverCode propagation so the Pair is not auto-curried.
        Expr::Binary {
            op: TokenKind::FatArrow,
            left,
            ..
        } if matches!(left.as_ref(), Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Str(_))) => {
            false
        }
        // Composition operators `o` and `∘` never auto-curry: their operands are
        // always treated as callables, so `(* + 1) o (* * 2)` should compose
        // two WhateverCodes rather than becoming a WhateverCode itself.
        Expr::Binary {
            op: TokenKind::Ident(name),
            ..
        } if name == "o" || name == "\u{2218}" => false,
        // `xx` replicates its LHS as a value N times (producing a Seq), so a
        // WhateverCode LHS is NOT composed — `(* - 1) xx 3` is a Seq of three
        // WhateverCodes, not a curried WhateverCode. Keep the historical
        // bare-`*` behavior (only the literal placeholder triggers wrapping).
        Expr::Binary {
            op: TokenKind::Ident(name),
            left,
            right,
            ..
        } if name == "xx" => contains_whatever(left) || contains_whatever(right),
        Expr::Binary { left, right, .. } => {
            (!is_grouped_bare_whatever(left) && contains_whatever(left))
                || (!is_grouped_bare_whatever(right) && contains_whatever(right))
                || is_wrapped_whatevercode(left)
                || is_wrapped_whatevercode(right)
        }
        // A hyper operator is not Whatever-aware: `(1, 2) »+» *` is a
        // WhateverCode like any other infix with a `*` operand (#16402).
        Expr::HyperOp { left, right, .. } | Expr::HyperFuncOp { left, right, .. } => {
            (!is_grouped_bare_whatever(left) && contains_whatever(left))
                || (!is_grouped_bare_whatever(right) && contains_whatever(right))
                || is_wrapped_whatevercode(left)
                || is_wrapped_whatevercode(right)
        }
        Expr::Unary { expr, .. } => {
            (!is_grouped_bare_whatever(expr) && contains_whatever(expr))
                || is_wrapped_whatevercode(expr)
        }
        Expr::PostfixOp { expr, .. } => contains_whatever(expr) || is_wrapped_whatevercode(expr),
        // Non-currying pseudo-methods evaluate immediately on Whatever AND on
        // an already-built WhateverCode: `*.WHAT` is `(Whatever)` and
        // `(* + 1).WHAT` is `(WhateverCode)` (see [`is_non_currying_method`]).
        Expr::MethodCall { target, name, .. }
            if name.with_str(is_non_currying_method)
                && (is_whatever_operand(target) || is_wrapped_whatevercode(target)) =>
        {
            false
        }
        // A hyper method call curries exactly like a plain one: `*.comb».uc` is
        // a WhateverCode, not an eager `Whatever.comb».uc`.
        Expr::MethodCall { target, .. }
        | Expr::DynamicMethodCall { target, .. }
        | Expr::HyperMethodCall { target, .. }
        | Expr::HyperMethodCallDynamic { target, .. } => {
            contains_whatever(target) || is_wrapped_whatevercode(target)
        }
        Expr::CallOn { target, .. } => {
            // Only the *target* of an invocation can curry: `(*.foo).(x)` invokes
            // the curried `*.foo`, and `*[0]([1,2,3])` invokes the curried `*[0]`.
            // A bare `*` (or compound Whatever) passed as a call *argument* is NOT
            // a curry point — it is a Whatever value handed to the callee. So
            // `&infix:<+>(*, 42)` invokes `&infix:<+>` with a Whatever argument
            // (which dies in `+`), it does NOT make a closure.
            contains_whatever(target)
        }
        // Only check target, not index: @a[*-1] should NOT make the whole expr a WhateverCode.
        // The [*-1] subscript handles its own WhateverCode wrapping.
        Expr::Index { target, .. } | Expr::MultiDimIndex { target, .. } => {
            contains_whatever(target) || is_wrapped_whatevercode(target)
        }
        // A zen slice is just the empty-subscript postcircumfix, so it curries
        // its target exactly as `Expr::Index` does: `*.{}` and `*[]` are
        // `WhateverCode`, not a bare `Whatever` (verified against raku).
        Expr::ZenSlice(target) => contains_whatever(target) || is_wrapped_whatevercode(target),
        // The brackets a zen slice was written with change nothing about it.
        Expr::Spelled(spelled)
            if matches!(
                spelled.spelling,
                crate::ast::spelled::Spelling::ZenBrackets(_)
            ) =>
        {
            contains_whatever(&spelled.expr)
        }
        // User-defined infix operators: `* quack 5`, `3 quack *`, etc.
        // Exclude flip-flop operators (ff, fff and variants) since `ff *` means
        // "stay true forever" and `*` should not trigger WhateverCode wrapping.
        Expr::InfixFunc {
            name, left, right, ..
        } => {
            let is_flipflop = matches!(
                name.as_str(),
                "ff" | "fff" | "^ff" | "ff^" | "^ff^" | "^fff" | "fff^" | "^fff^"
            );
            if is_flipflop {
                return false;
            }
            // A sequence operator the program declared itself (see
            // `sequence_operator_node`) takes the Whatever endpoint as-is,
            // exactly as the built-in `...` does above: rakudo exempts the
            // operator by symbol, not by which routine implements it.
            let is_sequence = matches!(
                name.as_str(),
                "..."
                    | "...^"
                    | "^..."
                    | "^...^"
                    | "\u{2026}"
                    | "\u{2026}^"
                    | "^\u{2026}"
                    | "^\u{2026}^"
            );
            if is_sequence {
                return false;
            }
            contains_whatever(left)
                || is_wrapped_whatevercode(left)
                || right
                    .iter()
                    .any(|e| contains_whatever(e) || is_wrapped_whatevercode(e))
        }
        // `todo/tickets/chained-compare-ast-node.md`: a chained comparison is
        // a single priming scope spanning every operand (measured against
        // rakudo: `(1 < * < 10)(0)` is `False`, one arity-1 `WhateverCode`).
        // A *bare* `*` in any operand makes the whole chain curry (recursing
        // via `contains_whatever` naturally finds it). Deliberately NOT
        // checked here: `is_wrapped_whatevercode` on an operand. Unlike the
        // generic `Expr::Binary` arm below (where an already-materialized
        // `(* - 1)` composes into `(* - 1) - 1`'s enclosing curry), a chain
        // is expanded well after parsing (`crate::chain_compare::expand`,
        // at compile time), by which point an operand that is itself a
        // `WhateverCurry` marker -- whether from an explicit `(* + 1)` or
        // from `wrap_smartmatch_rhs`'s autoprime of a compound SmartMatch
        // RHS -- must stay an independent, already-scoped closure rather
        // than being absorbed into the outer chain's arity: mirrors mutsu's
        // own pre-existing behaviour, where a chain never saw through to an
        // operand's already-built closure in the first place, because by
        // the time the old code's `&&`/`DoBlock` expansion reached the
        // enclosing `should_wrap_whatevercode` check, it was already a
        // shape `contains_whatever` does not recurse into. (This does mean
        // mutsu still does not compose a parenthesized curry like
        // `1 < (* + 1) < 10` across the whole chain the way rakudo does --
        // a narrower, pre-existing divergence this ticket does not fix,
        // since fixing it would need to re-derive composition rules this
        // gate never had to begin with.) Verified against both raku and the
        // behaviour before this ticket for the case that DOES matter here:
        // `("foo" ~~ *.chars == 3) ~~ Bool` is `True` (`*.chars` stays its
        // own WhateverCode, invoked once by `~~`, `False` compares against
        // `3` uncurried) -- roast/S03-smartmatch/disorganized.t.
        Expr::ChainedCompare { operands, .. } => operands.iter().any(contains_whatever),
        // A metaoperator application primes like the infix under it:
        // `5 R- *`, `(1, 2) X+ *`, `* Z *`. A `*` that ends a comma list
        // (`@a Z 1, *`) extends the list; `ArrayLiteral` is opaque here.
        Expr::MetaOp { left, right, .. } => {
            (!is_grouped_bare_whatever(left) && contains_whatever(left))
                || (!is_grouped_bare_whatever(right) && contains_whatever(right))
                || is_wrapped_whatevercode(left)
                || is_wrapped_whatevercode(right)
        }
        // A user-declared prefix/postfix operator is parsed as a call of its
        // `prefix:<op>` / `postfix:<op>` routine, but it is still an operator:
        // its operand curries exactly as the built-in unary's does, so
        // `-*.height` stays a `WhateverCode` when a program declares
        // `multi prefix:<->` (Red does). An ordinary call's arguments never
        // curry (`&infix:<+>(*, 42)` hands the callee a Whatever).
        e if operator_call_operands(e).is_some() => operator_call_operands(e)
            .into_iter()
            .flatten()
            .any(|a| contains_whatever(a) || is_wrapped_whatevercode(a)),
        _ => false,
    }
}

/// The operands of a user-declared prefix or postfix operator application.
///
/// Such an operator is parsed as a call of its `prefix:<op>` / `postfix:<op>`
/// routine, but it stays an operator for Whatever-currying: `-*.height` primes
/// whether `-` is the built-in or a program's `multi prefix:<->`. An ordinary
/// call's arguments never prime (`&infix:<+>(*, 42)` hands the callee a
/// Whatever), so only a call by an operator routine name answers `Some`.
/// `contains_whatever`, `count_whatever` and the placeholder replacement all
/// read the operands through this one accessor.
pub fn operator_call_operands(expr: &Expr) -> Option<&[Expr]> {
    // A user candidate of a core prefix keeps its RakuAST spelling.
    let expr = match expr {
        Expr::Spelled(spelled)
            if matches!(
                spelled.spelling,
                crate::ast::spelled::Spelling::UserPrefixOperator
            ) =>
        {
            &spelled.expr
        }
        expr => expr,
    };
    match expr {
        Expr::Call { name, args, .. } => name
            .with_str(|name| name.starts_with("prefix:<") || name.starts_with("postfix:<"))
            .then_some(args.as_slice()),
        _ => None,
    }
}
