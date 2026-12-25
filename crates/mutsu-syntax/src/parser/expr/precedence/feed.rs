use super::*;

/// Build a deferred `Expr::Feed` node, resolving the operator's direction so the
/// node always means "`source` flows into `sink`". Deferring the fold (rather than
/// folding into the sink call immediately) lets an assignment/declaration on the
/// textually-left side split it at Sequencer precedence (looser than `=`); see
/// `Expr::Feed` and `feed_leftmost_operand_mut`.
fn make_feed_node(op: FeedOp, left: Expr, right: Expr) -> Expr {
    let (source, sink, append, left_is_source) = match op {
        FeedOp::ToRight => (left, right, false, true),
        FeedOp::ToLeft => (right, left, false, false),
        FeedOp::AppendRight => (left, right, true, true),
        FeedOp::AppendLeft => (right, left, true, false),
    };
    Expr::Feed {
        source: Box::new(source),
        sink: Box::new(sink),
        append,
        left_is_source,
    }
}

/// Descend a (possibly chained) `Expr::Feed` to the mutable slot holding its
/// textually-leftmost operand — the one adjacent to a preceding `=`. For `==>`
/// chains that is the deepest `source`; for `<==` chains the deepest `sink`.
/// Used to split `my @a = … ==> …` so the declaration wraps that operand.
// ast-walkers: allow -- a spine: follows a feed chain to its leftmost operand
pub fn feed_leftmost_operand_mut(feed: &mut Expr) -> &mut Expr {
    match feed {
        Expr::Feed {
            source,
            sink,
            left_is_source,
            ..
        } => {
            if *left_is_source {
                feed_leftmost_operand_mut(source)
            } else {
                feed_leftmost_operand_mut(sink)
            }
        }
        other => other,
    }
}

/// `expr`, or the feed it is, with `build` applied to what the feed's written
/// first operand is. A parser that reads the last operand of an operator that
/// binds tighter than a feed gets that feed inside the operand; the operator
/// belongs to the feed's source (`1, 2 ==> f()`, `1 or 2 ==> f()`).
///
/// Only a `==>` moves outwards: what stands left of a `<==` is its sink, and
/// an operator application is none.
// Cost: O(k), k = operators of the feed chain, apart from `build`.
pub fn under_feed(mut expr: Expr, build: impl FnOnce(Expr) -> Expr) -> Expr {
    if !is_rightward_feed(&expr) {
        return build(expr);
    }
    let slot = feed_leftmost_operand_mut(&mut expr);
    let operand = std::mem::replace(slot, Expr::Literal(crate::ast::Literal::NIL));
    *slot = build(operand);
    expr
}

/// Whether `expr` is a bare `==>` / `==>>` application.
// Cost: O(1).
fn is_rightward_feed(expr: &Expr) -> bool {
    matches!(
        expr,
        Expr::Feed {
            left_is_source: true,
            ..
        }
    )
}

/// Give a feed operator its real precedence: looser than the comma. The
/// per-element parse leaves `1, 2 ==> f()` as `[1, Feed(2 ==> f())]`; the items
/// before the feed join its written first operand, and `finish` makes the list
/// of them. `Err` hands back items that end in no feed.
// Cost: O(n), n = number of list items, apart from `finish`.
pub fn lift_feed_in_list(
    mut items: Vec<Expr>,
    finish: impl FnOnce(Vec<Expr>) -> Expr,
) -> Result<Expr, Vec<Expr>> {
    match items.pop() {
        Some(feed) if is_rightward_feed(&feed) => Ok(under_feed(feed, |own| {
            items.push(own);
            finish(items)
        })),
        Some(last) => {
            items.push(last);
            Err(items)
        }
        None => Err(items),
    }
}

/// The list of `items` under the operators looser than the comma that they
/// hold: a feed and the word logicals.
// Cost: O(n), n = items plus the operands of those operators.
// ast-walkers: allow -- builds the list of a feed's first operand, not a walk
pub fn list_or_feed(items: Vec<Expr>) -> Expr {
    match lift_feed_in_list(items, list_or_feed) {
        Ok(feed) => feed,
        Err(items) => super::loose_list::lift_loose_infixes(items, Expr::ArrayLiteral)
            .unwrap_or_else(Expr::ArrayLiteral),
    }
}

/// Whether a feed operator stands at `input`.
// Cost: O(1).
pub(in crate::parser) fn starts_with_feed(input: &str) -> bool {
    parse_feed_op(input).is_some()
}

/// The feed operators after `left`, a complete operand read up to `input`.
/// This is rakudo's `Sequencer` precedence, the loosest there is: each further
/// operand is a comma list with its word logicals.
// Cost: O(n), n = length of the operators and their operands.
pub(in crate::parser) fn feed_tail(input: &str, mut left: Expr) -> PResult<'_, Expr> {
    let mut rest = input;
    loop {
        let (r, _) = ws(rest)?;
        // A feed operator may start a continuation line: `==>` and `<==` can
        // never begin a statement, so crossing a newline is unambiguous.
        let Some((op, len)) = parse_feed_op(r) else {
            return Ok((rest, left));
        };
        let (operand, _) = ws(&r[len..])?;
        let (after, right) =
            crate::parser::stmt::assign::parse_feed_operand(operand).map_err(|err| {
                enrich_expected_error(
                    err,
                    "expected expression after feed operator",
                    operand.len(),
                )
            })?;
        // `a <== b <== c`: the data flows from `c` through `b` into `a`.
        let leftward = matches!(op, FeedOp::ToLeft | FeedOp::AppendLeft);
        let (after, right) = if leftward {
            feed_tail(after, right)?
        } else {
            (after, right)
        };
        let sink = if leftward { &left } else { &right };
        if let Some(message) = refused_sink(sink) {
            return Err(PError::fatal_at(message.to_string(), r));
        }
        left = make_feed_node(op, left, right);
        rest = after;
    }
}

/// Why rakudo refuses to feed into `sink`, or `None` for the routine calls and
/// variables it takes.
// Cost: O(1).
fn refused_sink(sink: &Expr) -> Option<&'static str> {
    let taken = match sink {
        Expr::CodeVar(_) => {
            return Some(
                "A feed may not sink values into a code object. \
                 Did you mean a call like 'say()' instead?",
            );
        }
        Expr::Var(_)
        | Expr::ArrayVar(_)
        | Expr::HashVar(_)
        | Expr::Call { .. }
        | Expr::CallOn { .. } => true,
        Expr::BareWord(name) => !crate::parser::sink_describe::is_type_name(name),
        Expr::DoStmt(stmt) => matches!(stmt.as_ref(), crate::ast::Stmt::VarDecl { .. }),
        _ => false,
    };
    (!taken).then_some(
        "Only routine calls or variables that can '.append' may appear on either side of feed \
         operators.",
    )
}
