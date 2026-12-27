use super::*;

/// Parse labeled statement: `LABEL: <statement>`.
/// Loop-like statements keep the label on the loop node for last/next/redo.
/// Other statements are wrapped in `Stmt::Label`.
pub fn labeled_loop_stmt(input: &str) -> PResult<'_, Stmt> {
    let (rest, label) = ident(input)?;
    // A statement label requires the colon immediately after the identifier
    // (`LABEL:`). Whitespace before the colon means this is not a label but a
    // call with a colonpair/object-hash argument (e.g. `is-deeply :{...}, ...`).
    if !rest.starts_with(':') || rest.starts_with("::") {
        return Err(PError::expected("labeled loop"));
    }
    let rest = &rest[1..]; // consume ':'
    let has_space_after_colon = rest.chars().next().is_some_and(char::is_whitespace);
    if !has_space_after_colon
        && !rest.starts_with('{')
        && !["for", "while", "until", "loop", "repeat", "do"]
            .iter()
            .any(|word| keyword(word, rest).is_some())
    {
        return Err(PError::expected("labeled loop"));
    }
    let (rest, _) = ws(rest)?;
    let prefixed = prefixed_for(rest);

    // Record the label before its body is parsed, so a `next`/`last`/`redo
    // <label>` inside the body recognises it. Only the loop/block forms below
    // register — a label on any other statement cannot be the target of a
    // loop control.
    if rest.starts_with('{')
        || prefixed.is_some()
        || ["for", "while", "until", "loop", "repeat", "do"]
            .iter()
            .any(|kw| keyword(kw, rest).is_some())
    {
        crate::parser::stmt::simple::register_loop_label(&label, input);
    }

    // Check which loop keyword follows
    // `LABEL: for ...` is the ordinary `for` statement with the label stamped
    // on: a private copy of the `for` grammar here missed the `<->` rw pointy
    // block (Markit's `OUTERMOSTFOR: for @lines <-> $l`), placeholder loop
    // parameters and the `&`/sigilless parameter scoping.
    if keyword("for", rest).is_some() {
        let (r, mut stmt) = super::for_loops::for_stmt(rest)?;
        stamp_for_label(&mut stmt, &label);
        return Ok((r, stmt));
    }
    // `LABEL: hyper for ...`: the label is the loop's too.
    if let Some((mode, rest)) = prefixed {
        let lazy = mode == crate::ast::ForMode::Lazy;
        let (r, mut stmt) = super::for_loops::for_stmt_with_mode(rest, mode)?;
        stamp_for_label(&mut stmt, &label);
        if lazy {
            // A term: sinking it runs the loop.
            stmt = Stmt::Expr(Expr::DoStmt(Box::new(stmt)));
        }
        return Ok((r, stmt));
    }
    if keyword("while", rest).is_some() {
        return super::while_until::parse_loop(rest, false, Some(label));
    }
    if keyword("until", rest).is_some() {
        return super::while_until::parse_loop(rest, true, Some(label));
    }
    if keyword("loop", rest).is_some() {
        // Delegate to `loop_stmt` so both the C-style `loop (init; cond; step)
        // { ... }` header and the infinite `loop { ... }` form are handled, then
        // stamp the label onto the returned loop node.
        let (r, mut stmt) = loop_stmt(rest)?;
        if label_kept_loop(&mut stmt, &label) {
            return Ok((r, stmt));
        }
        if let Stmt::Loop {
            init,
            cond,
            step,
            body,
            repeat,
            is_until,
            is_bare_term: false,
            ..
        } = stmt
        {
            return Ok((
                r,
                Stmt::Loop {
                    init,
                    cond,
                    step,
                    body,
                    repeat,
                    label: Some(label),
                    is_until,
                    is_bare_term: false,
                },
            ));
        }
        return Ok((r, stmt));
    }
    if keyword("repeat", rest).is_some() {
        // Delegate to `repeat_stmt` so both `repeat while/until` and
        // `repeat { ... } while/until` forms are handled, then stamp the
        // label onto the returned loop node.
        let (r, mut stmt) = repeat_stmt(rest)?;
        if label_kept_loop(&mut stmt, &label) {
            return Ok((r, stmt));
        }
        if let Stmt::Loop {
            init,
            cond,
            step,
            body,
            repeat,
            is_until,
            is_bare_term: false,
            ..
        } = stmt
        {
            return Ok((
                r,
                Stmt::Loop {
                    init,
                    cond,
                    step,
                    body,
                    repeat,
                    label: Some(label),
                    is_until,
                    is_bare_term: false,
                },
            ));
        }
        return Ok((r, stmt));
    }

    // Label before `do` block: `A: do { ... }`, and label before bare block:
    // `A: { ... }`. Neither is a loop construct in rakudo — `last`/`next`/
    // `redo A` inside either must raise `X::ControlFlow` ("labeled ... without
    // loop construct"), not iterate or silently exit — so both lower to a
    // labelled `Expr::DoBlock` (the same node plain expression-position
    // `do { ... }` uses), not a loop, which already has exactly that
    // not-a-loop-but-`leave`-targetable behaviour
    // (`vm/vm_do_block.rs::exec_do_block_expr_op`).
    // Used to lower to a dummy `Stmt::For` carrying `Nil`, which made both
    // forms wrongly behave as a one-iteration loop
    // (`todo/tickets/labelled-bare-block-is-not-a-loop-construct.md`).
    // `do` before a block only: `check: do given $which { ... }` (LibGit2) is
    // the label on an ordinary `do <statement>` expression statement, parsed by
    // the generic labeled-statement path below.
    if let Some(r) = keyword("do", rest)
        && ws(r).is_ok_and(|(r, _)| r.starts_with('{'))
    {
        let (r, _) = ws(r)?;
        let (r, body) = block(r)?;
        return Ok((
            r,
            Stmt::Expr(Expr::DoBlock {
                body,
                label: Some(label),
                origin: crate::ast::DoBlockOrigin::SourceBlock,
            }),
        ));
    }
    if rest.starts_with('{') {
        let (r, body) = block(rest)?;
        return Ok((
            r,
            Stmt::Expr(Expr::spelled(
                Expr::DoBlock {
                    body,
                    label: Some(label),
                    origin: crate::ast::DoBlockOrigin::SourceBlock,
                },
                || crate::ast::spelled::Spelling::LabelledBlock,
            )),
        ));
    }

    // Generic labeled statement: LABEL: <statement>. A statement-initial
    // `IDENT:` followed by whitespace is a label even when `IDENT` names a
    // declared sub: rakudo reads `trim: "x"` as the label `trim` on the
    // statement `"x"`, not as a colon-listop call (#18283).
    let (r, stmt) = statement(rest)?;
    Ok((
        r,
        Stmt::Label {
            name: label,
            stmt: Box::new(stmt),
        },
    ))
}

/// Stamp `label` on the `Stmt::For` that [`super::for_loops::for_stmt`] returns.
// Cost: O(1).
fn stamp_for_label(stmt: &mut Stmt, label: &str) {
    let inner = match stmt {
        Stmt::Ast(node) => match node.as_mut() {
            crate::ast::parsed::ParsedStmt::For { stmt, .. } => stmt.as_mut(),
            _ => return,
        },
        other => other,
    };
    if let Stmt::For { label: slot, .. } = inner {
        *slot = Some(label.to_string());
    }
}

/// The `for` behind a `hyper`, `race` or `lazy` at `input`, with its mode.
// Cost: O(w), w = the white space before the `for`.
fn prefixed_for(input: &str) -> Option<(crate::ast::ForMode, &str)> {
    use crate::ast::ForMode;
    [
        ("hyper", ForMode::Hyper),
        ("race", ForMode::Race),
        ("lazy", ForMode::Lazy),
    ]
    .into_iter()
    .find_map(|(word, mode)| {
        let (rest, _) = ws1(keyword(word, input)?).ok()?;
        keyword("for", rest).is_some().then_some((mode, rest))
    })
}

/// Stamp `label` on `stmt` when it is a `loop` / `repeat` a `.AST` parse
/// keeps in its RakuAST shape (ADR-10723 Stage 2); whether it was one.
// Cost: O(1).
fn label_kept_loop(stmt: &mut Stmt, label: &str) -> bool {
    let Stmt::Ast(node) = stmt else {
        return false;
    };
    if let crate::ast::parsed::ParsedStmt::Loop(l) = node.as_mut() {
        l.label = Some(label.to_string());
    }
    true
}
