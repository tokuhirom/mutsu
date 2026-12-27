//! Expression-level recursion for the `*` leaf classifier (see `super`'s
//! module doc). This is where the section 2.1 leaf-classification table
//! actually lives: each arm below picks, for its own operand positions,
//! whether a nested `*` stays a value (`mark_value_leaf`) or becomes an
//! argument (the default `mark_expr` recursion, which converts a bare
//! `Expr::Whatever` it reaches directly).

use super::{mark_opt_value_leaf, mark_stmts, mark_value_leaf};
use crate::ast::Expr;
use crate::ast::flip_flop::is_flip_flop_name;
use crate::token_kind::TokenKind;

/// The six non-currying pseudo-methods: `*.WHAT` evaluates eagerly on the
/// `Whatever` value itself rather than curried, so their target is a value
/// position (`*.WHICH` / `*.abs` are ordinary methods and DO curry).
fn is_noncurrying_pseudo_method(name: &str) -> bool {
    matches!(name, "WHAT" | "WHO" | "HOW" | "WHERE" | "DEFINITE" | "VAR")
}

pub(super) fn mark_expr(expr: &mut Expr) {
    // ADR-0033 Phase 4: this same top-down walk is also the priming-*scope*
    // authority. At a thunk barrier (or a ternary) each operand is its own
    // scope, so plant a `WhateverCurry` marker around it *before* recursing —
    // the recursion below then classifies the leaves inside the new marker
    // exactly as it would have classified them in place.
    crate::whatever_curry::plant_here(expr);
    mark_expr_after_plant(expr);
}

/// The body of an `Expr::WhateverCurry` marker. It is already *inside* a scope,
/// so the every-expression planting of ADR-0033 Phase 3 must not run on it —
/// re-wrapping the same expression would recurse forever. Barrier splitting
/// still applies: an operand of a `&&` under the marker is its own scope.
fn mark_curry_body(expr: &mut Expr) {
    crate::whatever_curry::plant_barriers_here(expr);
    mark_expr_after_plant(expr);
}

/// A method call's target: `(*).abs` primes through its one layer of
/// parentheses, while `((*)).abs` calls the method on the `Whatever` value.
// Cost: O(n), n = size of the target.
fn mark_target(target: &mut Expr) {
    if let Expr::Grouped(inner) = target
        && matches!(inner.as_ref(), Expr::Whatever)
    {
        **inner = Expr::WhateverArg;
        return;
    }
    mark_expr(target);
}

fn mark_expr_after_plant(expr: &mut Expr) {
    match expr {
        Expr::Whatever => *expr = Expr::WhateverArg,
        // Already classified (re-running mark_expr should never happen in
        // practice, but stay idempotent) or out of scope for priming (`**`).
        Expr::WhateverArg | Expr::HyperWhatever => {}
        Expr::RegexLiteral { .. } => {}
        Expr::MatchRegexTree { .. } => {}
        // A dynamic `:pos`/`:continue`/`:nth`/`:x` argument is a value position, same
        // as any other adverb-argument slot (e.g. array-literal items above).
        Expr::MatchRegexDynamicAdverbs {
            pos_expr,
            continue_expr,
            nth_expr,
            x_expr,
            ..
        } => {
            for e in [pos_expr, continue_expr, nth_expr, x_expr]
                .into_iter()
                .flatten()
            {
                mark_value_leaf(e);
            }
        }
        // A marker's un-curried body is exactly the "argument" role: recurse
        // straight through, no wrapper of its own.
        Expr::WhateverCurry(inner, ..) => mark_curry_body(inner),
        // A parenthesized `*` is a value (`say (*)`, `((*) + 1)`), as in
        // Rakudo; only a method call's target primes through one layer of
        // parentheses (`(*).abs`, see `mark_target`).
        Expr::Grouped(inner) => mark_value_leaf(inner),
        // A spelled term (ADR-12199) holds a word list, which has no `*`:
        // classify what it wraps as if the wrapper were not there.
        Expr::Spelled(spelled) => mark_expr(&mut spelled.expr),
        // Comma-list positions: `1, *, 2`, `[*]`, `\(*, 1)`.
        Expr::ArrayLiteral(items)
        | Expr::BracketArray(items, _)
        | Expr::CaptureLiteral(items, _) => {
            for item in items {
                mark_value_leaf(item);
            }
        }
        // `:a(*)`: the value stands alone in its parentheses, a grouping a
        // bare `*` is a value in (raku's `Term::Whatever`); `:a(* + 1)` still
        // curries.
        Expr::Binary {
            left,
            op: TokenKind::FatArrow,
            right,
            form: crate::ast::BinaryForm::ColonPairValue,
        } => {
            mark_expr(left);
            mark_value_leaf(right);
        }
        // Under `S` every operand primes: `1 S.. *`, `1 Sxx *`.
        Expr::Binary {
            left,
            right,
            form: crate::ast::BinaryForm::Sequential,
            ..
        } => {
            mark_expr(left);
            mark_expr(right);
        }
        Expr::Binary {
            left, op, right, ..
        } => match op {
            // Range/series endpoints: `1..*` / `1..*-1`, `1,2...*`.
            TokenKind::DotDot
            | TokenKind::DotDotCaret
            | TokenKind::CaretDotDot
            | TokenKind::CaretDotDotCaret
            | TokenKind::DotDotDot
            | TokenKind::DotDotDotCaret => {
                mark_value_leaf(left);
                mark_value_leaf(right);
            }
            // `xx` replicates its operand as a value; `x` (string repeat)
            // curries both operands instead (`1 x *` is `Argument` even
            // though mutsu plants no `WhateverCurry` there — ADR-0033
            // section 2.1's scope-independence example) and so takes the
            // default arm below.
            TokenKind::Ident(name) if name == "xx" => {
                mark_value_leaf(left);
                mark_value_leaf(right);
            }
            _ => {
                mark_expr(left);
                mark_expr(right);
            }
        },
        // `todo/tickets/chained-compare-ast-node.md`: each operand is an
        // ordinary argument position, same as a `Binary` comparison's
        // operands (the chain as a whole is one priming scope, not a thunk
        // barrier — see `is_thunk_barrier`/`contains_whatever`).
        Expr::ChainedCompare { operands, .. } => {
            for o in operands {
                mark_expr(o);
            }
        }
        Expr::Unary { expr, .. } | Expr::PostfixOp { expr, .. } => mark_expr(expr),
        Expr::Contextualizer { inner, .. } => mark_expr(inner),
        Expr::MethodCall {
            target, name, args, ..
        } => {
            if name.with_str(is_noncurrying_pseudo_method) {
                mark_value_leaf(target);
            } else {
                mark_target(target);
            }
            for a in args {
                mark_value_leaf(a);
            }
        }
        Expr::DynamicMethodCall {
            target,
            name_expr,
            args,
            ..
        } => {
            mark_expr(target);
            mark_expr(name_expr);
            for a in args {
                mark_value_leaf(a);
            }
        }
        Expr::HyperMethodCall { target, args, .. } => {
            mark_target(target);
            for a in args {
                mark_value_leaf(a);
            }
        }
        Expr::HyperMethodCallDynamic {
            target,
            name_expr,
            args,
            ..
        } => {
            mark_expr(target);
            mark_expr(name_expr);
            for a in args {
                mark_value_leaf(a);
            }
        }
        // `*(1)` invokes the bare Whatever *value* (dies at runtime — no
        // CALL-ME); only a compound target (`(*+1)(5)`) curries.
        Expr::CallOn { target, args } => {
            mark_value_leaf(target);
            for a in args {
                mark_value_leaf(a);
            }
        }
        // Whole-slice subscript: `@a[*]` is a value, `@a[*-1]` is compound.
        Expr::Index { target, index, .. } => {
            mark_expr(target);
            mark_value_leaf(index);
        }
        Expr::MultiDimIndex {
            target, dimensions, ..
        } => {
            mark_expr(target);
            for d in dimensions {
                mark_value_leaf(d);
            }
        }
        Expr::MultiDimIndexAssign {
            target,
            dimensions,
            value,
            ..
        } => {
            mark_expr(target);
            for d in dimensions {
                mark_value_leaf(d);
            }
            mark_value_leaf(value);
        }
        Expr::IndexAssign {
            target,
            index,
            value,
            ..
        } => {
            mark_expr(target);
            mark_value_leaf(index);
            mark_value_leaf(value);
        }
        Expr::Ternary {
            cond,
            then_expr,
            else_expr,
        } => {
            mark_expr(cond);
            mark_expr(then_expr);
            mark_expr(else_expr);
        }
        // `($x = *)` / `($x := *)` in expression position.
        Expr::AssignExpr { expr, .. } => mark_value_leaf(expr),
        // The same, as a `.AST` parse keeps it (ADR-10723 Stage 2).
        Expr::Ast(node) => match node.as_mut() {
            crate::ast::parsed::ParsedExpr::Assign(a) => {
                mark_expr(&mut a.target);
                mark_value_leaf(&mut a.source);
            }
            crate::ast::parsed::ParsedExpr::CompoundAssign(a) => {
                mark_expr(&mut a.target);
                mark_expr(&mut a.source);
            }
            crate::ast::parsed::ParsedExpr::Supply(body) => mark_stmts(body),
            crate::ast::parsed::ParsedExpr::Lowered { .. } => {}
            crate::ast::parsed::ParsedExpr::HyperAssign(a) => {
                mark_expr(&mut a.target);
                mark_expr(&mut a.value);
            }
            crate::ast::parsed::ParsedExpr::InlineSubset(declaration) => {
                super::stmt::mark_stmt(declaration)
            }
            crate::ast::parsed::ParsedExpr::HyperPrefix(p) => mark_expr(&mut p.operand),
            crate::ast::parsed::ParsedExpr::ObjectHash(entries) => {
                for entry in entries {
                    mark_expr(entry);
                }
            }
            crate::ast::parsed::ParsedExpr::WordList(list) => {
                for item in &mut list.items {
                    match item {
                        crate::ast::parsed::WordItem::Expr(expr) => mark_expr(expr),
                        crate::ast::parsed::WordItem::Atom { string, .. } => mark_expr(string),
                    }
                }
            }
            crate::ast::parsed::ParsedExpr::WordsAtom(atom) => mark_expr(&mut atom.string),
            crate::ast::parsed::ParsedExpr::ImportedTerm(_) => {}
            crate::ast::parsed::ParsedExpr::SubscriptAdverbs(s) => {
                mark_expr(&mut s.subscript);
                for pair in &mut s.pairs {
                    mark_expr(pair);
                }
            }
            crate::ast::parsed::ParsedExpr::AtomicVar(a) => {
                if let crate::ast::parsed::AtomicVar::Store { value, .. } = a {
                    mark_expr(value);
                }
            }
        },
        // A source-preserving compound assignment has three views of its
        // children: the source target/RHS used by RakuAST and the expanded
        // execution expression used by the compiler. An enclosing
        // `WhateverCurry`, when present, wraps this source marker and the
        // closure builder reconstructs its execution expansion from `rhs`.
        Expr::CompoundAssign {
            target,
            rhs,
            expanded,
            ..
        } => {
            mark_expr(target);
            mark_expr(rhs);
            mark_expr(expanded);
        }
        Expr::Call { args, name, .. } => {
            // Not an annotation: ADR-0115's CORE type fold, which needs this
            // walk's whole-program reach (see `parser::core_type_fold`).
            crate::parser::core_type_fold::fold_nqp_operands(*name, args);
            for a in args {
                mark_value_leaf(a);
            }
        }
        Expr::UserRoutineCall { args, .. } | Expr::LvalueCall { args, .. } => {
            for a in args {
                mark_value_leaf(a);
            }
        }
        // A parenthesized bareword pair keeps its value-position Whatever.
        // A non-bareword pair lowered from ApplyInfix has no inner Grouped
        // marker, so each operand participates in the enclosing curry.
        Expr::PositionalPair(inner) => match inner.as_mut() {
            Expr::Grouped(grouped) => match grouped.as_mut() {
                Expr::Binary {
                    op: TokenKind::FatArrow,
                    right,
                    ..
                } => mark_value_leaf(right),
                other => mark_expr(other),
            },
            Expr::Binary {
                op: TokenKind::FatArrow,
                left,
                right,
                ..
            } => {
                mark_expr(left);
                mark_expr(right);
            }
            other => mark_expr(other),
        },
        Expr::InfixFunc {
            name, left, right, ..
        } => {
            if is_flip_flop_name(name) {
                mark_value_leaf(left);
                for r in right {
                    mark_value_leaf(r);
                }
            } else {
                mark_expr(left);
                for r in right {
                    mark_expr(r);
                }
            }
        }
        Expr::HyperOp { left, right, .. } | Expr::HyperFuncOp { left, right, .. } => {
            mark_expr(left);
            mark_expr(right);
        }
        // Z/X/R meta-operators: a Whatever operand is always `Argument`
        // (measured), even for Z/X where mutsu plants no `WhateverCurry`.
        Expr::MetaOp { left, right, .. } => {
            mark_expr(left);
            mark_expr(right);
        }
        Expr::Reduction { expr, .. } => mark_expr(expr),
        Expr::Feed { source, sink, .. } => {
            mark_expr(source);
            mark_expr(sink);
        }
        Expr::Hash(pairs, _) => {
            for (_, value) in pairs {
                mark_opt_value_leaf(value);
            }
        }
        Expr::DoBlock { body, .. }
        | Expr::Block(body)
        | Expr::AnonSub { body, .. }
        | Expr::Gather(body)
        | Expr::Lambda { body, .. }
        | Expr::PhaserExpr { body, .. }
        | Expr::Once { body } => mark_stmts(body),
        // A closure with an explicit signature carries expressions there too —
        // a parameter default and a `where` constraint.
        Expr::AnonSubParams {
            body, param_defs, ..
        } => {
            super::mark_param_defs(param_defs);
            mark_stmts(body);
        }
        Expr::Try { body, catch } => {
            mark_stmts(body);
            if let Some(catch) = catch {
                mark_stmts(catch);
            }
        }
        Expr::DoStmt(stmt) => super::stmt::mark_stmt(stmt),
        Expr::Exists { target, arg, .. } => {
            mark_expr(target);
            if let Some(arg) = arg {
                mark_expr(arg);
            }
        }
        Expr::ZenSlice(inner)
        | Expr::Eager(inner)
        | Expr::Itemize(inner)
        | Expr::DeitemizeForBind(inner)
        | Expr::IndexBindValue(inner)
        | Expr::TopicDotAssign(inner)
        | Expr::IndirectTypeLookup(inner)
        | Expr::IndirectTypeLookupTail { head: inner, .. } => mark_expr(inner),
        Expr::IndirectCodeLookup { package, .. } => mark_expr(package),
        Expr::SymbolicDeref { expr, .. } => mark_expr(expr),
        Expr::SymbolicDerefAssign { expr, value, .. } => {
            mark_expr(expr);
            mark_value_leaf(value);
        }
        Expr::IndirectTypeLookupAssign { expr, value }
        | Expr::IndirectSymbolBind { expr, value, .. } => {
            mark_expr(expr);
            mark_value_leaf(value);
        }
        Expr::HyperSlice { target, .. } => mark_expr(target),
        Expr::StringInterpolation(parts) => {
            for p in parts {
                mark_expr(p);
            }
        }
        // Terminal / irrelevant to Whatever-priming: no `Expr` children (or
        // children that cannot syntactically hold a bare `*`, e.g. regex/
        // substitution literals whose pattern is stored as raw text).
        Expr::Literal(_)
        | Expr::Host(_)
        | Expr::LiteralSrc(_, _)
        | Expr::ShadowableTermKeyword { .. }
        | Expr::ExportTermOrCall { .. }
        | Expr::BareWord(_)
        | Expr::HeredocInterpolation(..)
        | Expr::Var(_)
        | Expr::CaptureVar(_)
        | Expr::ArrayVar(_)
        | Expr::HashVar(_)
        | Expr::CodeVar(_)
        | Expr::EnvIndex(_)
        | Expr::MatchRegex(_)
        | Expr::Subst { .. }
        | Expr::NonDestructiveSubst { .. }
        | Expr::Transliterate { .. }
        | Expr::GivenPointyTopic
        | Expr::RoutineMagic
        | Expr::BlockMagic
        | Expr::ControlFlow { .. }
        | Expr::PseudoStash(_) => {}
    }
}
