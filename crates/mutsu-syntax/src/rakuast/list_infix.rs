//! List-infix normalization of a parenthesized list or a listop argument list:
//! the columnar lift of `Z` / `X` meta-ops and `minmax` across the comma, the
//! Whatever-curry of a standalone `X` / `Z`, chained zip metas and sequence
//! waypoints. One implementation for the parser and for `rakuast::lower`.

use crate::ast::Expr;
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;

/// The `zip(...)` call a chain of three or more `Z` operands runs as,
/// remembering that it was written as the chain (`Spelling::ZipChain`).
// Cost: O(1).
fn zip_chain_call(args: Vec<Expr>) -> Expr {
    Expr::spelled(
        Expr::Call {
            name: Symbol::intern("zip"),
            args,
            listop: false,
        },
        || crate::ast::spelled::Spelling::ZipChain,
    )
}

/// Whether the metaoperator application `meta` over `op` is a list infix, so
/// that the comma lists around it are its operands. `Z` and `X` always are;
/// any other metaoperator keeps the precedence of the operator under it
/// (`1, 2 R~ 3` is `1, (2 R~ 3)`, `1, 2 RZ 3, 4` is `(1, 2) RZ (3, 4)`).
// Cost: O(k), k = length of `op`.
pub(crate) fn is_list_infix_meta(meta: &str, op: &str) -> bool {
    if matches!(meta, "Z" | "X") {
        return true;
    }
    // `1, 2 RX[&op] 3, 4`.
    if let Some(infix) = super::function_meta::routine_infix(op) {
        return infix.metas.contains(['X', 'Z']);
    }
    let mut op = op;
    loop {
        if matches!(
            op,
            "Z" | "X"
                | ","
                | "..."
                | "...^"
                | "…"
                | "…^"
                | "and"
                | "or"
                | "xor"
                | "andthen"
                | "orelse"
                | "notandthen"
        ) || is_list_infix_func(op)
        {
            return true;
        }
        match super::meta_infix::nested_meta(op) {
            Some(("Z" | "X", _)) => return true,
            Some((_, base)) => op = base,
            None => return false,
        }
    }
}

/// Whether `expr` is a metaoperator application [`is_list_infix_meta`] accepts.
// Cost: O(k), k = length of the operator.
fn is_list_infix_node(expr: &Expr) -> bool {
    matches!(expr, Expr::MetaOp { meta, op, .. } if is_list_infix_meta(meta, op))
}

/// Finalize a flat (comma-separated) parenthesized list.
/// Lifts embedded meta-ops (X/Z), minmax, and handles Whatever-curry.
// ast-walkers: allow -- builds the list of a feed's first operand, not a walk
pub fn finalize_paren_list(items: Vec<Expr>) -> Expr {
    // A feed is looser than the comma: `(1, 2 ==> f())` feeds `(1, 2)`.
    let items = match crate::parser::lift_feed_in_list(items, finalize_paren_list) {
        Ok(feed) => return feed,
        Err(items) => items,
    };
    // So are the word logicals: `(1, 2 and 3)` is `(1, 2) and 3`.
    let items = match crate::parser::lift_loose_infixes(items, finalize_paren_list) {
        Ok(loose) => return loose,
        Err(items) => items,
    };
    let items = unprime_list_items(items);
    let lifted = lift_meta_ops_in_paren_list(items);
    if let Some(expr) = lift_minmax_in_paren_list(&lifted) {
        return expr;
    }
    // If lifting produced a single MetaOp, return it unwrapped
    // (the Z/X meta-op already produces a list result)
    if lifted.len() == 1
        && (is_list_infix_node(&lifted[0])
            || matches!(lifted[0].peel_spelled(), Expr::Call { name, .. } if *name == Symbol::intern("zip")))
    {
        return maybe_curry_xz_metaop(lifted.into_iter().next().unwrap());
    }
    // A standalone X/Z meta-op element with Whatever operands curries into a
    // WhateverCode (e.g. `(* X+ *, 5)`); list-operand metaops were already folded
    // by the lift above and left as plain (extending) MetaOps.
    let lifted = lifted.into_iter().map(maybe_curry_xz_metaop).collect();
    Expr::ArrayLiteral(lifted)
}

/// Lift a top-level list-infix meta-op (`Z`/`X`) or `minmax` across an
/// unparenthesized listop argument list. Raku's list-infix operators are LOOSER
/// than the comma separating listop arguments, so `say 100, 200 Z+ 42, 23` is
/// `say((100, 200) Z+ (42, 23))` — the whole comma level is one operand — not
/// `say(100, (200 Z+ (42, 23)))`. The per-argument parse leaves the meta-op with
/// only its immediately-preceding element as its left operand (and the comma
/// tail absorbed on the right); this reuses the same columnar lift the
/// parenthesized-list finalizer applies (`finalize_paren_list`) to pull the
/// leading arguments into the left operand.
///
/// Analogous to `try_parse_sequence_arg_list` (parser), which does the same absorption
/// for the sequence operator (`...`). Returns an ordinary comma list untouched
/// (no top-level meta-op/minmax), so the caller keeps its per-argument handling.
pub fn lift_list_infix_in_arg_list(items: Vec<Expr>) -> Vec<Expr> {
    let items = match crate::parser::lift_declared_infixes(items, finalize_paren_list) {
        Ok(loose) => return vec![loose],
        Err(items) => items,
    };
    let items = unprime_list_items(items);
    let has_metaop = items.iter().any(is_list_infix_node);
    if !has_metaop && lift_minmax_in_paren_list(&items).is_none() {
        return items;
    }
    let lifted = lift_meta_ops_in_paren_list(items);
    if let Some(expr) = lift_minmax_in_paren_list(&lifted) {
        return vec![expr];
    }
    lifted.into_iter().map(maybe_curry_xz_metaop).collect()
}

/// Undo the priming of the `X`/`Z` applications in a comma list. Each element
/// was parsed (and primed) before the list around it was known: in
/// `1, 2, * Z 3, 4` the `*` ends the left list, which it extends, and in
/// `1, 2 X~ * X~ 3, 4` the whole comma level belongs under one WhateverCode.
/// The caller primes again once the operands are complete.
// Cost: O(n + c), n = items, c = length of the operator chains.
fn unprime_list_items(items: Vec<Expr>) -> Vec<Expr> {
    if items.len() < 2 {
        return items;
    }
    items.into_iter().map(unprime_xz_metaop).collect()
}

/// `expr` without the WhateverCode around an `X`/`Z` application, and without
/// those around the applications that lead its chain.
fn unprime_xz_metaop(mut expr: Expr) -> Expr {
    let is_xz = |e: &Expr| matches!(e, Expr::MetaOp { meta, .. } if meta == "X" || meta == "Z");
    let mut link = &mut expr;
    loop {
        if matches!(&*link, Expr::WhateverCurry(body, _) if is_xz(body))
            && let Expr::WhateverCurry(body, _) = std::mem::replace(link, Expr::Whatever)
        {
            *link = *body;
        }
        if !is_xz(link) {
            break;
        }
        let Expr::MetaOp { left, .. } = link else {
            break;
        };
        link = left.as_mut();
    }
    expr
}

/// Whatever-curry an X/Z meta-op when (and only when) a *standalone* `*` operand
/// makes it a WhateverCode. A `*` that is merely the trailing element of a
/// comma-list operand is a list *extender* (zip/cross repeats the last element),
/// not a curry placeholder, so an `ArrayLiteral` operand never triggers currying.
pub fn maybe_curry_xz_metaop(expr: Expr) -> Expr {
    if matches!(&expr, Expr::MetaOp { meta, .. } if meta == "X" || meta == "Z")
        && crate::parser::should_wrap_whatevercode(&expr)
    {
        Expr::curry(expr)
    } else {
        expr
    }
}

/// Whether an infixed-function node (`Expr::InfixFunc`) is a list-infix
/// operator -- looser than the comma, so the comma list around it belongs to
/// its operands: the built-in `minmax`, or a user infix declared at that level
/// (`is equiv<Z>`, `is equiv(&infix:<...>)`, or looser; #9405).
fn is_list_infix_func(name: &str) -> bool {
    match crate::parser::lookup_custom_infix_precedence(name) {
        Some(level) => level < crate::parser::PREC_COMMA,
        // A declaration without a precedence trait keeps the core level.
        None => matches!(name, "minmax" | "X" | "Z"),
    }
}

/// Lift a list-infix infixed function (see [`is_list_infix_func`]) across the
/// comma list it sits in: the elements before it join its left operand and
/// the ones after it its right operand.
fn lift_minmax_in_paren_list(items: &[Expr]) -> Option<Expr> {
    // One neighbour is enough: `5 minmax 3, 2` is `5 minmax (3, 2)`.
    if items.len() < 2 {
        return None;
    }
    // A Whatever-curried list infix leading the list (`* op a, b`, curried
    // when its element was parsed) takes the rest of the list into its right
    // operand too, and stays curried: `@x.map: * op a, b` is
    // `@x.map: { $_ op (a, b) }`, as `(1,2).map(* Z 7, 8)` is in rakudo.
    if let Expr::WhateverCurry(inner, ..) = &items[0]
        && let Expr::InfixFunc {
            name,
            left,
            right,
            modifier: None,
        } = inner.as_ref()
        && right.len() == 1
        && is_list_infix_func(name)
    {
        let mut rhs_items: Vec<Expr> = vec![right[0].clone()];
        rhs_items.extend_from_slice(&items[1..]);
        return Some(Expr::curry(Expr::InfixFunc {
            name: name.clone(),
            left: left.clone(),
            right: vec![Expr::ArrayLiteral(rhs_items)],
            modifier: None,
        }));
    }
    let idx = items.iter().position(|expr| {
        matches!(
            expr,
            Expr::InfixFunc {
                name,
                modifier: None,
                right,
                ..
            } if is_list_infix_func(name)
                // `$a X $b X $c` is one node over every operand.
                && (right.len() == 1 || matches!(name.as_str(), "X" | "Z"))
        )
    })?;
    let Expr::InfixFunc {
        name,
        left,
        right,
        modifier,
    } = &items[idx]
    else {
        return None;
    };

    let mut lhs_items: Vec<Expr> = items[..idx].to_vec();
    lhs_items.push((**left).clone());

    let (last, between) = right.split_last()?;
    let mut rhs_items: Vec<Expr> = vec![last.clone()];
    rhs_items.extend_from_slice(&items[idx + 1..]);

    let lhs = if lhs_items.len() == 1 {
        lhs_items.remove(0)
    } else {
        Expr::ArrayLiteral(lhs_items)
    };
    let rhs = if rhs_items.len() == 1 {
        rhs_items.remove(0)
    } else {
        Expr::ArrayLiteral(rhs_items)
    };

    Some(Expr::InfixFunc {
        name: name.clone(),
        left: Box::new(lhs),
        right: between.iter().cloned().chain([rhs]).collect(),
        modifier: modifier.clone(),
    })
}

/// One token of a comma list that holds sequence operators: an operand
/// element, or the `...` between two operand lists.
enum SeqToken {
    Item(Expr),
    Op,
}

/// Flatten `expr` into the tokens of a `...` chain: a `l ... r` splits into
/// `l`'s tokens, the operator and `r`. Only the left spine of a chain is a
/// chain (`a ... b ... c` nests to the left), so this follows that spine and
/// looks at nothing else. `None` when a `...^` is involved: rakudo refuses to
/// chain it with anything ("Only identical operators may be list
/// associative"), so such a list keeps its own lowering.
// Cost: O(k), k = operators on the spine.
fn sequence_tokens(expr: Expr, out: &mut Vec<SeqToken>) -> Option<()> {
    use crate::token_kind::TokenKind;
    let mut rights = Vec::new();
    let mut head = expr;
    loop {
        match head {
            Expr::Binary {
                left,
                op: TokenKind::DotDotDot,
                right,
                ..
            } => {
                rights.push(*right);
                head = *left;
            }
            Expr::Binary {
                op: TokenKind::DotDotDotCaret,
                ..
            } => return None,
            other => {
                out.push(SeqToken::Item(other));
                break;
            }
        }
    }
    for right in rights.into_iter().rev() {
        out.push(SeqToken::Op);
        out.push(SeqToken::Item(right));
    }
    Some(())
}

/// Lower a comma list whose elements hold two or more `...` operators to the
/// list-associative call `infix:<...>(g0, g1, ...)`: raku's `...` binds more
/// loosely than the comma, so `1 ... 3, 10 ... 20` is `1 ... (3, 10) ... 20`.
/// `seeds` are the list's elements before the first operator's left operand.
/// `None` when the list has fewer than two operators (the plain binary form
/// already covers it) or uses `...^`.
// Cost: O(n), n = elements of the list.
pub fn sequence_chain_call(seeds: Vec<Expr>, items: Vec<Expr>) -> Option<Expr> {
    let mut tokens: Vec<SeqToken> = seeds.into_iter().map(SeqToken::Item).collect();
    for item in items {
        sequence_tokens(item, &mut tokens)?;
    }
    if tokens.iter().filter(|t| matches!(t, SeqToken::Op)).count() < 2 {
        return None;
    }
    let mut groups: Vec<Vec<Expr>> = vec![Vec::new()];
    for token in tokens {
        match token {
            SeqToken::Op => groups.push(Vec::new()),
            SeqToken::Item(e) => groups.last_mut()?.push(e),
        }
    }
    let args = groups
        .into_iter()
        .map(|mut group| {
            if group.len() == 1 {
                group.remove(0)
            } else {
                Expr::ArrayLiteral(group)
            }
        })
        .collect();
    Some(Expr::Call {
        name: crate::symbol::Symbol::intern("infix:<...>"),
        args,
        listop: false,
    })
}

pub fn normalize_sequence_waypoints(expr: Expr) -> Expr {
    // `(a ... (b, c) ... d)`: a directly nested chain.
    if let Expr::Binary {
        left,
        op: crate::token_kind::TokenKind::DotDotDot,
        ..
    } = &expr
        && matches!(
            left.as_ref(),
            Expr::Binary {
                op: crate::token_kind::TokenKind::DotDotDot,
                ..
            }
        )
        && let Some(call) = sequence_chain_call(Vec::new(), vec![expr.clone()])
    {
        return call;
    }
    // `(a ... b, c ... d)`: the paren parser read the first `...` and took
    // the rest of the comma list as its right operand.
    if let Expr::Binary {
        left,
        op: crate::token_kind::TokenKind::DotDotDot,
        right,
        ..
    } = &expr
        && let Expr::ArrayLiteral(items) = right.as_ref()
    {
        let mut all = vec![Expr::Binary {
            left: left.clone(),
            op: crate::token_kind::TokenKind::DotDotDot,
            right: Box::new(
                items
                    .first()
                    .cloned()
                    .unwrap_or(Expr::Literal(crate::ast::Literal::NIL)),
            ),
            form: Default::default(),
        }];
        all.extend(items.iter().skip(1).cloned());
        if !items.is_empty()
            && let Some(call) = sequence_chain_call(Vec::new(), all)
        {
            return call;
        }
    }
    match expr {
        Expr::Binary {
            left, op, right, ..
        } if matches!(
            op,
            crate::token_kind::TokenKind::DotDotDot | crate::token_kind::TokenKind::DotDotDotCaret
        ) =>
        {
            let right = match *right {
                Expr::ArrayLiteral(items) => Expr::ArrayLiteral(
                    items
                        .into_iter()
                        .map(|item| match item {
                            Expr::Binary {
                                left,
                                op:
                                    crate::token_kind::TokenKind::DotDotDot
                                    | crate::token_kind::TokenKind::DotDotDotCaret,
                                right,
                                ..
                            } => Expr::ArrayLiteral(vec![*left, *right]),
                            other => other,
                        })
                        .collect(),
                ),
                other => other,
            };
            Expr::Binary {
                left,
                op,
                right: Box::new(right),
                form: Default::default(),
            }
        }
        other => other,
    }
}

// ast-walkers: allow -- a rewrite along the operand chain of an X/Z metaoperator
pub fn normalize_chained_zip_meta(expr: Expr) -> Expr {
    match expr {
        Expr::MetaOp {
            meta,
            op,
            left,
            right,
        } if meta == "Z" => {
            // Case 2 (checked first, on the operands as written): left is
            // itself a Z MetaOp with the same op, e.g. (A Z B Z C Z D) where
            // left = Z(Z(A, B), C). Collect the whole chain into one multi-way
            // zip call. Normalizing `left` first would already have turned its
            // own chain into a `zip(A, B, C)` call, and the outer level then
            // nested it: `(1 Z 2 Z 3 Z 4)` came out `((1, 2, 3), 4)`.
            if let Expr::MetaOp {
                meta: ref inner_meta,
                op: ref inner_op,
                ..
            } = *left
                && inner_meta == "Z"
                && *inner_op == op
                && super::function_meta::routine_infix(&op).is_none()
            {
                let mut args: Vec<Expr> = left
                    .flatten_meta_chain("Z", &op)
                    .into_iter()
                    .cloned()
                    .map(normalize_chained_zip_meta)
                    .collect();
                args.push(normalize_chained_zip_meta(*right));
                if !op.is_empty() {
                    args.push(Expr::Binary {
                        left: Box::new(Expr::Literal(crate::ast::Literal::str_from("with"))),
                        op: TokenKind::FatArrow,
                        right: Box::new(Expr::CodeVar(format!("infix:<{}>", op))),
                        form: Default::default(),
                    });
                }
                return zip_chain_call(args);
            }
            let left = normalize_chained_zip_meta(*left);
            let right = normalize_chained_zip_meta(*right);

            // Case 1: left is an ArrayLiteral whose last element is a nested Z MetaOp.
            // e.g. (a, b Z+ c, d) Z+ (e, f)
            if let Expr::ArrayLiteral(mut left_items) = left.clone()
                && let Expr::ArrayLiteral(right_items) = right.clone()
                && let Some(Expr::MetaOp {
                    meta: inner_meta,
                    op: inner_op,
                    left: inner_left,
                    right: inner_right,
                }) = left_items.pop()
                && inner_meta == "Z"
                && inner_op == op
                && super::function_meta::routine_infix(&op).is_none()
                && let Expr::ArrayLiteral(inner_right_items) = *inner_right
            {
                let mut first_col = left_items;
                first_col.push(*inner_left);
                let to_expr = |col: Vec<Expr>| {
                    if col.len() == 1 {
                        col.into_iter().next().unwrap()
                    } else {
                        Expr::ArrayLiteral(col)
                    }
                };
                let mut args = vec![
                    to_expr(first_col),
                    to_expr(inner_right_items),
                    to_expr(right_items),
                ];
                // A BARE `Z` has no inner operator, so it must not carry a
                // `with` adverb -- `infix:<>` names nothing. (Case 2 below has
                // always had this guard; this arm and the paren-list lift did
                // not, which is what made `(1, 2 Z <a b> Z <c d>)` fail.)
                if !op.is_empty() {
                    args.push(Expr::Binary {
                        left: Box::new(Expr::Literal(crate::ast::Literal::str_from("with"))),
                        op: TokenKind::FatArrow,
                        right: Box::new(Expr::CodeVar(format!("infix:<{}>", op))),
                        form: Default::default(),
                    });
                }
                return zip_chain_call(args);
            }

            Expr::MetaOp {
                meta,
                op,
                left: Box::new(left),
                right: Box::new(right),
            }
        }
        other => other,
    }
}

fn lift_meta_ops_in_paren_list(items: Vec<Expr>) -> Vec<Expr> {
    let meta_idx = items.iter().position(is_list_infix_node);
    if let Some(idx) = meta_idx
        && idx > 0
        && let Expr::MetaOp {
            meta,
            op,
            left,
            right,
        } = &items[idx]
    {
        // Flatten left-nested same-op chains into column lists.
        // Example source shape:
        //   (a, (b Zop c,d) Zop e,f)
        // becomes columns:
        //   (a,b), (c,d), (e,f)
        let as_column = |expr: &Expr| match expr {
            Expr::ArrayLiteral(items) => items.clone(),
            other => vec![other.clone()],
        };
        let mut columns_rev: Vec<Vec<Expr>> = vec![as_column(right)];
        let mut chain_left = left.as_ref().clone();
        while let Expr::MetaOp {
            meta: inner_meta,
            op: inner_op,
            left: inner_left,
            right: inner_right,
        } = &chain_left
        {
            if *inner_meta != *meta || *inner_op != *op {
                break;
            }
            columns_rev.push(as_column(inner_right));
            chain_left = *inner_left.clone();
        }
        let mut first_col: Vec<Expr> = items[..idx].to_vec();
        first_col.push(chain_left);
        columns_rev.push(first_col);
        columns_rev.reverse();

        let col_to_expr = |col: Vec<Expr>| {
            if col.len() == 1 {
                col.into_iter().next().unwrap()
            } else {
                Expr::ArrayLiteral(col)
            }
        };
        // A standalone `*` column (`(1,2 Z~ * Z~ 3,4)`) makes the whole chain a
        // WhateverCode. We must keep it as a nested meta-op so the curry logic in
        // `maybe_curry_xz_metaop` can wrap it; the lazy multi-arg `zip` call form
        // (used for plain `Z` chains to preserve laziness) is not curryable.
        let has_standalone_whatever = columns_rev
            .iter()
            .any(|col| col.len() == 1 && matches!(col[0], Expr::Whatever));
        let lifted_expr = if *meta == "Z"
            && columns_rev.len() > 2
            && !has_standalone_whatever
            && super::function_meta::routine_infix(op).is_none()
        {
            let mut args: Vec<Expr> = columns_rev.into_iter().map(col_to_expr).collect();
            // A BARE `Z` chain zips into tuples with no combining operator, so
            // it takes no `with` adverb: emitting one built `infix:<>`, which
            // names nothing, and `(1, 2 Z <a b> Z <c d>)` died reporting the
            // failed operator lookup as "Two terms in a row". Only `Zop`
            // (`Z+`, `Z~`, ...) carries the adverb -- which is why the `Z+`
            // spelling of the very same shape always worked.
            if !op.is_empty() {
                args.push(Expr::Binary {
                    left: Box::new(Expr::Literal(crate::ast::Literal::str_from("with"))),
                    op: TokenKind::FatArrow,
                    right: Box::new(Expr::CodeVar(format!("infix:<{}>", op))),
                    form: Default::default(),
                });
            }
            zip_chain_call(args)
        } else {
            // Left-fold the columns into a nested meta-op chain. This handles X
            // chains of any arity (`a X~ b X~ c` => `(a X~ b) X~ c`, previously
            // the trailing columns were dropped) and curryable Z chains alike.
            let mut iter = columns_rev.into_iter().map(col_to_expr);
            let mut acc = iter.next().unwrap_or(Expr::ArrayLiteral(Vec::new()));
            for col in iter {
                acc = Expr::MetaOp {
                    meta: meta.clone(),
                    op: op.clone(),
                    left: Box::new(acc),
                    right: Box::new(col),
                };
            }
            acc
        };

        let mut result = vec![lifted_expr];
        result.extend(items[idx + 1..].to_vec());
        return result;
    }
    items
}
