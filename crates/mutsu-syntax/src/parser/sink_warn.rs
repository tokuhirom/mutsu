//! Compile-time "Useless use of ... in sink context" warning analysis.
//!
//! Raku warns when a pure, side-effect-free value or expression is evaluated in
//! sink (void) context, where its result is discarded. This pass walks the
//! top-level (mainline) statement list — where every statement is in sink
//! context — and recurses into the bodies of bare blocks and control-flow
//! constructs (which remain in sink context). The bodies of routines, packages,
//! closures and phasers, where the final statement is usually a value, are
//! `sink_bodies`' part.
//!
//! Only genuinely useless expressions are flagged: literals, plain variable
//! reads, pure operators applied to useless operands, pairs and empty parens.
//! Anything that may have a side effect (calls, method calls, assignments,
//! declarations, `say`/`print`, regex matches, ...) is never flagged.

use super::sink_describe::{
    describe_literal, describe_literal_with_src, distributes_sink, is_callsite_line_marker,
    is_operator_expr, is_pure_operator_expr, is_term_named_by_text, is_type_name,
    is_unreported_var, is_word_quote, pure_op_symbol, pure_prefix_symbol, short_circuit_value,
};
use crate::ast::parsed::ParsedStmt;
use crate::ast::{DoBlockOrigin, Expr, SrcSpan, Stmt};

/// Walk a sink-context statement list. `nil_hint` is true when these statements
/// are the body of a loop/topicalizer modifier, where Raku suggests using `Nil`
/// to suppress the warning. `line` tracks the source line a sink warning
/// found here should be attributed to: it starts at whatever the caller last
/// saw and is updated on every `Stmt::SetLine` marker encountered, mirroring
/// how the compiler/runtime derive "current line" from the same markers
/// (this pass runs post-parse over the whole `Stmt` tree, so there is no raw
/// source-text position left to compute it from directly).
// ast-walkers: allow -- propagates sink context: visits sink positions only, by design
pub(super) fn walk_stmts(stmts: &[Stmt], nil_hint: bool, line: &std::cell::Cell<i64>) {
    for (i, stmt) in stmts.iter().enumerate() {
        match stmt {
            // `my $d = 6, 3`: the declaration's trailing items are one list
            // headed by the declared scalar (the statement's value). That head
            // is not a user-written term, so only the trailing items can be
            // useless.
            Stmt::Expr(Expr::ArrayLiteral(elems))
                if is_decl_value_head(&stmts[i.saturating_sub(1)..i], elems) =>
            {
                for e in &elems[1..] {
                    warn_expr_sink(e, nil_hint, line.get());
                }
            }
            _ => walk_stmt(stmt, nil_hint, line),
        }
    }
}

thread_local! {
    /// The span of the statement the last `SetLine` marker placed, until the
    /// statement after it is walked: a sunk expression that IS that statement
    /// is named by its source text, as rakudo names it.
    static STATEMENT_SPAN: std::cell::Cell<SrcSpan> = const { std::cell::Cell::new(SrcSpan::NONE) };
    /// The span of the source statement being walked. It outlives
    /// `STATEMENT_SPAN`: a declaration's tail (`my $v but True`) and the
    /// elements of a list have no span of their own and are looked up in it.
    static SOURCE_SPAN: std::cell::Cell<SrcSpan> = const { std::cell::Cell::new(SrcSpan::NONE) };
}

/// A top-level statement the sink walk passes over: it ends the statement
/// span the last `SetLine` placed, as [`walk_stmt`] would.
// Cost: O(1).
pub(super) fn skip_statement() {
    STATEMENT_SPAN.with(|s| s.set(SrcSpan::NONE));
}

// ast-walkers: allow -- propagates sink context: visits sink positions only, by design
pub(super) fn walk_stmt(stmt: &Stmt, nil_hint: bool, line: &std::cell::Cell<i64>) {
    if let Stmt::SetLine(n, span) = stmt {
        line.set(*n);
        STATEMENT_SPAN.with(|s| s.set(*span));
        SOURCE_SPAN.with(|s| s.set(*span));
        super::sink_bodies::note_statement_start(span.from);
        return;
    }
    let span = STATEMENT_SPAN.with(|s| s.replace(SrcSpan::NONE));
    match stmt {
        Stmt::SetLine(..) => {}
        Stmt::Expr(e) => warn_statement_expr(e, nil_hint, line.get(), span, None),
        // The statements a desugaring groups (`:($a, $b) := @c`): written
        // blocks open with a marker.
        Stmt::Block(body) if is_modifier_body(body) => {}
        // Bare blocks stay in sink context.
        Stmt::Block(body) => walk_sunk_body(body, false, line),
        // Loop / topicalizer bodies are sunk. The "(use Nil instead...)" hint is
        // only emitted for the statement-modifier form (`1 while 0`), not the
        // block form (`while 0 { 1 }`); the modifier desugaring leaves the body
        // without a leading SetLine marker.
        Stmt::For { body, .. }
        | Stmt::Given { body, .. }
        | Stmt::While { body, .. }
        | Stmt::Loop { body, .. } => walk_sunk_body(body, is_modifier_body(body), line),
        // Conditionals are sunk but do not suggest `Nil`. So is a `when` or
        // `default` in a sunk list: what it succeeds with is dropped with the
        // list's own value (`sink_bodies::walk_value_body` has the other case).
        Stmt::If {
            then_branch,
            else_branch,
            ..
        } => {
            walk_sunk_body(then_branch, false, line);
            walk_sunk_body(else_branch, false, line);
        }
        Stmt::When { body, .. } | Stmt::Default(body) => walk_sunk_body(body, false, line),
        // The same, for a conditional a `.AST` parse keeps in its RakuAST
        // shape (ADR-10723 Stage 2).
        Stmt::Ast(node) => match node.as_ref() {
            // A modified statement is sunk. Only a loop or topicalizer
            // modifier alone (`1 while 0`) suggests `Nil`.
            ParsedStmt::Modified(m) => {
                let nil_hint = m.condition.is_none() && m.loop_.is_some();
                match m.stmt.as_ref() {
                    Stmt::Expr(e) => {
                        warn_statement_expr(e, nil_hint, line.get(), SrcSpan::NONE, Some(span))
                    }
                    stmt => walk_stmt(stmt, nil_hint, line),
                }
            }
            // A declaration with a tail (`my $x = 1, 123`, `my $x = 1 and 2`) is
            // sunk like the plain `SyntheticBlock([head, tail])` it lowers to.
            ParsedStmt::DeclTail { head, tail } => {
                walk_stmt(head, false, line);
                match tail {
                    Expr::ArrayLiteral(elems)
                        if is_decl_value_head(std::slice::from_ref(head.as_ref()), elems) =>
                    {
                        for e in &elems[1..] {
                            warn_expr_sink(e, nil_hint, line.get());
                        }
                    }
                    // `my $v but True`: the whole statement is named.
                    _ => warn_statement_expr(tail, nil_hint, line.get(), span, None),
                }
            }
            // `take 1, 2 and 3`: the operand after the `take`.
            ParsedStmt::TakeLogicalTail { op, right, .. } => {
                super::sink_operands::warn_short_circuit_value(op, right, line.get());
            }
            // A declaration with sunk list items: each statement is sunk.
            ParsedStmt::CommaDecls(stmts) => walk_stmts(stmts, false, line),
            // The same for a `.=` declaration with a list (`my Int $c .= new(), 5`).
            ParsedStmt::CallAssignList { head, items } => {
                walk_stmt(head, false, line);
                for e in items {
                    warn_expr_sink(e, nil_hint, line.get());
                }
            }
            other if other.inner_stmt().is_some() => {
                if let Some(stmt) = other.inner_stmt() {
                    walk_stmt(stmt, nil_hint, line);
                }
            }
            other => {
                for block in other.blocks() {
                    walk_sunk_body(&block.body, false, line);
                }
            }
        },
        // Everything else (declarations, calls, say/print, assignments, and the
        // bodies of subs/classes/etc.) is not analysed for sink warnings.
        _ => {}
    }
}

/// The source statement being walked.
// Cost: O(1).
pub(super) fn source_span() -> SrcSpan {
    SOURCE_SPAN.with(std::cell::Cell::get)
}

/// Whether `elems` is the value list the parser appends after a scalar
/// declaration with trailing comma items (`my $d = 6, 3`): its head is the
/// variable a `VarDecl` in the same desugaring block declares.
// Cost: O(m), m = statements in `body`.
fn is_decl_value_head(body: &[Stmt], elems: &[Expr]) -> bool {
    decl_value_head(elems).is_some_and(|head| body.iter().any(|s| declared_scalar(s) == Some(head)))
}

/// The variable heading a declaration's value list (see [`is_decl_value_head`]).
// Cost: O(1).
pub(super) fn decl_value_head(elems: &[Expr]) -> Option<&str> {
    match elems.first() {
        Some(Expr::Var(head)) => Some(head.as_str()),
        _ => None,
    }
}

/// The variable a `VarDecl` statement declares.
// Cost: O(1).
pub(super) fn declared_scalar(stmt: &Stmt) -> Option<&str> {
    match stmt {
        Stmt::VarDecl { name, .. } => Some(name.as_str()),
        Stmt::Ast(node) => match node.as_ref() {
            ParsedStmt::WillDecl { decl, .. } => match decl.as_ref() {
                Stmt::VarDecl { name, .. } => Some(name.as_str()),
                _ => None,
            },
            _ => None,
        },
        _ => None,
    }
}

/// The statements of `body` that are genuinely in sink context when the block's
/// final statement is its value: everything up to (and not including) the last
/// real statement. Trailing bookkeeping markers (`SetLine`) are not statements
/// and are kept out of the reckoning.
pub(super) fn sunk_prefix(body: &[Stmt]) -> &[Stmt] {
    let markers = crate::ast::TailSkip::Markers;
    // A `;` too many after the value (`do { 1;; }`) is no statement of its own.
    let valued =
        |stmt: &Stmt| !markers.skips(stmt) && !crate::ast::spelled::is_empty_statement(stmt);
    match body.iter().rposition(valued) {
        Some(last) => &body[..last],
        None => body,
    }
}

/// Walk the body of a sunk block. Its last statement is sunk too, unless the
/// block reads its own value to decide what to undo.
// Cost: O(n), n = size of the body.
pub(super) fn walk_sunk_body(body: &[Stmt], nil_hint: bool, line: &std::cell::Cell<i64>) {
    if super::sink_bodies::reads_own_value(body) {
        super::sink_bodies::walk_value_body(body, line);
    } else {
        walk_stmts(body, nil_hint, line);
    }
}

/// A loop/topicalizer body produced by a statement modifier (`1 while 0`) is a
/// single statement with no leading `SetLine` marker, unlike a brace block.
fn is_modifier_body(body: &[Stmt]) -> bool {
    !matches!(body.first(), Some(Stmt::SetLine(..)))
}

/// Warn for an expression evaluated in sink context. Comma lists distribute the
/// sink to each element.
// ast-walkers: allow -- propagates sink context: visits sink positions only, by design
pub(super) fn warn_expr_sink(expr: &Expr, nil_hint: bool, line: i64) {
    match expr {
        // A parenthesized expression is never reported, whatever it holds
        // (`(5);`, `(1, 2);`, `(1 + 2);` are silent on rakudo); only an
        // empty `()` is still a useless value. A bare comma list without
        // the parentheses distributes the sink below (`(1, 2), 3;` reports
        // the 3 alone).
        Expr::Grouped(inner) => {
            if matches!(inner.as_ref(), Expr::ArrayLiteral(elems) if elems.is_empty()) {
                emit("()".to_string(), nil_hint, line);
            }
        }
        // A term whose spelling the parse kept (`<42i>`): the wrapper only
        // records how it was written, never what it is.
        Expr::Spelled(spelled) => warn_expr_sink(&spelled.expr, nil_hint, line),
        Expr::DoBlock {
            body,
            origin: DoBlockOrigin::SourceBlock,
            ..
        } => {
            super::sink_bodies::walk_sunk_value(body, nil_hint, line);
        }
        // `start { ... }` / `quietly { ... }` as a statement: nothing reads
        // the block's value either.
        Expr::Call { name, args, .. }
            if matches!(args.as_slice(), [Expr::AnonSub { is_block: true, .. }])
                && name.with_str(|n| matches!(n, "start" | "quietly" | "sink")) =>
        {
            if let [Expr::AnonSub { body, .. }] = args.as_slice() {
                super::sink_bodies::walk_sunk_value(body, nil_hint, line);
            }
        }
        // A pointy block nobody calls: rakudo sinks it like a bare one.
        Expr::Lambda {
            body,
            is_whatever_code: false,
            ..
        }
        | Expr::AnonSubParams {
            body,
            declarator: crate::ast::RoutineDeclarator::PointyBlock,
            ..
        } => super::sink_bodies::walk_sunk_value(body, nil_hint, line),
        Expr::DoStmt(stmt) => {
            super::sink_bodies::note_sunk_value(stmt);
            walk_stmt(stmt, nil_hint, &std::cell::Cell::new(line));
        }
        Expr::Ternary {
            then_expr,
            else_expr,
            ..
        } => {
            warn_expr_sink(then_expr, nil_hint, line);
            warn_expr_sink(else_expr, nil_hint, line);
        }
        // A bare comma list `1, 2` distributes sink to each element. An empty
        // `()` is itself a useless value.
        Expr::ArrayLiteral(elems) => {
            if elems.is_empty() {
                emit("()".to_string(), nil_hint, line);
            } else {
                for e in elems {
                    warn_expr_sink(e, nil_hint, line);
                }
            }
        }
        _ => {
            if let Some((operator, value)) = short_circuit_value(expr) {
                super::sink_operands::warn_short_circuit_value(operator, value, line);
            } else if let Some(desc) = describe_useless(expr) {
                emit(desc, nil_hint, line);
            }
        }
    }
}

/// [`warn_expr_sink`] for an expression that is a whole statement, `span`
/// being the statement's: the worry names it by its source text (`Useless use
/// of 1  +   2`), as rakudo does, and points at it.
/// `modified` is the span of the statement that `expr` opens and a modifier
/// ends (`$x + 1 while f()`), whose text is not the expression's.
// Cost: O(n), n = the size of the expression (plus the statement's text).
fn warn_statement_expr(
    expr: &Expr,
    nil_hint: bool,
    line: i64,
    span: SrcSpan,
    modified: Option<SrcSpan>,
) {
    // The text is read back only for what is reported: most statements are
    // not sunk at all (an `EVAL`'s value tail), and it costs more than
    // parsing them (#22586).
    let text = || super::primary::span_text::span_text(span);
    let desc = if let Some(desc) = literal_statement(expr, text) {
        desc
    } else if distributes_sink(expr) {
        // A list, a parenthesized expression and a `do` block distribute or
        // suppress the sink; only a single term or operator is reported here.
        warn_expr_sink(expr, nil_hint, line);
        return;
    } else if is_operator_expr(expr) {
        if !is_pure_operator_expr(expr) {
            return;
        }
        // An operator after a declaration (`my $v but True`) takes the
        // declaration as its operand, so the whole statement is named.
        let span = if span.is_some() || modified.is_some() {
            span
        } else {
            SOURCE_SPAN.with(std::cell::Cell::get)
        };
        let text = || super::primary::span_text::span_text(span);
        // `$x²` is a postfix, which rakudo does not report.
        text()
            .or_else(|| describe_useless(expr))
            .filter(|t| !t.ends_with(is_superscript))
    } else if let Some((block, src)) = item_block(expr).zip(text())
        && src.starts_with("$(")
    {
        super::sink_bodies::walk_value_body_first(block, line);
        Some(src)
    } else {
        describe_useless(expr).or_else(|| text().filter(|t| is_term_named_by_text(expr, t)))
    };
    let Some(desc) = desc else {
        return;
    };
    emit_at(desc, nil_hint, line, Some(modified.unwrap_or(span).from));
}

/// What names a literal that is a whole statement, whose source is `text`:
/// `None` for another expression, `Some(None)` for a literal never reported.
// Cost: O(l), l = length of the statement's text.
fn literal_statement(expr: &Expr, text: impl Fn() -> Option<String>) -> Option<Option<String>> {
    match expr {
        // `<a b>` is one constant, not a list of two.
        Expr::ArrayLiteral(_) => {
            let words = text().filter(|t| is_word_quote(t))?;
            Some(Some(format!("constant string {words}")))
        }
        Expr::Literal(v) => Some(match text() {
            // `<1/2>` is the value it reads as.
            Some(src)
                if is_word_quote(&src) && matches!(v.view(), crate::ast::LitView::Rat(..)) =>
            {
                describe_literal_with_src(v, src.trim_matches(['<', '>', ' ']))
            }
            Some(src) => describe_literal_with_src(v, &src),
            None => describe_literal(v),
        }),
        _ => None,
    }
}

/// The statements of an item contextualizer that holds more than a term
/// (`$(3; 4)`, `$(let $a = 3; $a)`).
// Cost: O(1).
fn item_block(expr: &Expr) -> Option<&[Stmt]> {
    match expr {
        Expr::MethodCall { target, .. } => match target.as_ref() {
            Expr::DoBlock {
                body,
                origin: DoBlockOrigin::Desugar,
                ..
            } => Some(body),
            _ => None,
        },
        _ => None,
    }
}

/// How the source statement being walked spells the string `s`, for a string
/// in a list, which has no span of its own.
// Cost: O(n), n = the statement's length.
fn string_spelling(s: &str) -> Option<String> {
    let text = super::primary::span_text::span_text(SOURCE_SPAN.with(std::cell::Cell::get))?;
    [("'", "'"), ("\"", "\""), ("<", ">"), ("q[", "]")]
        .iter()
        .map(|(open, close)| format!("{open}{s}{close}"))
        .filter_map(|spelled| Some((text.find(&spelled)?, spelled)))
        .min()
        .map(|(_, spelled)| spelled)
}

/// Whether `c` is a superscript digit or sign.
// Cost: O(1).
fn is_superscript(c: char) -> bool {
    matches!(c, '\u{b2}' | '\u{b3}' | '\u{b9}' | '\u{2070}'..='\u{207f}')
}

fn emit(desc: String, nil_hint: bool, line: i64) {
    emit_at(desc, nil_hint, line, None);
}

/// Report "Useless use of `desc` in sink context" as one of rakudo's
/// "Potential difficulties", pointing at unit offset `at` when it is known.
// Cost: O(l), l = the length of the pointed-at line.
pub(super) fn emit_at(desc: String, nil_hint: bool, line: i64, at: Option<u32>) {
    let suffix = if nil_hint {
        " (use Nil instead to suppress this warning)"
    } else {
        ""
    };
    // A multi-line expression keeps its line breaks, indented like the rest
    // of the worry.
    let desc = desc.replace('\n', "\n    ");
    super::sink_bodies::note_position(line, at);
    super::add_parse_worry(
        format!("Useless use of {} in sink context{}", desc, suffix),
        line,
        at.and_then(super::primary::span_text::here_pointer),
    );
}

/// Returns the description (the "X" in "Useless use of X in sink context") if
/// `expr` is a pure, side-effect-free value/expression, otherwise `None`.
// ast-walkers: allow -- propagates sink context: visits sink positions only, by design
pub(super) fn describe_useless(expr: &Expr) -> Option<String> {
    if let Some(name) = crate::ast::anonymous_variable_name(expr) {
        return Some(name.to_string());
    }
    match expr {
        Expr::Grouped(inner) => describe_useless(inner),
        Expr::Spelled(spelled) => describe_useless(&spelled.expr),
        Expr::PositionalPair(inner) => describe_useless(inner),
        Expr::Literal(v) => {
            let spelled = v.as_str().and_then(string_spelling);
            match spelled {
                Some(src) => describe_literal_with_src(v, &src),
                None => describe_literal(v),
            }
        }
        // A source-preserving numeric literal: describe by the inner value's
        // category but render the number using the original source text so the
        // warning keeps the radix / scientific / Unicode form the user wrote.
        Expr::LiteralSrc(v, src) => describe_literal_with_src(v, src),
        // A `Var` node whose name already carries a sigil (`@a`, `%h`) is a
        // synthetic artifact of `:=` bind desugaring — the trailing result
        // expression a container bind leaves in its SyntheticBlock — not a
        // user-written bare scalar. A real bare `@a` parses to `ArrayVar("a")`,
        // so this never suppresses a genuine sink warning; it only stops the
        // spurious "Useless use of $@a in sink context" on `my @a := @b`.
        // The reserved `$self` lexical key already carries its sigil (ADR-0061),
        // so it must be reported before the generic sigiled-name skip below.
        Expr::Var(n) if n == crate::env_key_names::LEX_SELF => {
            Some(crate::env_key_names::LEX_SELF.to_string())
        }
        Expr::Var(n) if n.starts_with(['$', '@', '%', '&']) => None,
        Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_) if is_unreported_var(expr) => None,
        // `$.name` / `@.name` / `%.name` is a method call on `self`
        // (`gather { $.take-subs }` in Test::Describe), never a useless value.
        Expr::Var(n) | Expr::ArrayVar(n) | Expr::HashVar(n) if n.starts_with('.') => None,
        // Mentioning a placeholder (`{ $^c }`) declares a parameter.
        Expr::Var(n) | Expr::ArrayVar(n) | Expr::HashVar(n) if n.starts_with(['^', ':']) => None,
        Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_) => expr.sigiled_var_name(),
        Expr::ArrayLiteral(elems) if elems.is_empty() => Some("()".to_string()),
        Expr::BareWord(s) if is_type_name(s) => Some(s.clone()),
        Expr::Binary { op, .. } => {
            pure_op_symbol(op)?;
            // The operator's value is useless whatever its operands do:
            // rakudo reports `f() + 1` too (#18973). Rakudo names the
            // expression by its spelling, which `render_source` approximates
            // (the whole-statement case reads the source itself); an operand
            // it cannot render leaves an element of a list unreported.
            render_source(expr)
        }
        Expr::Unary { op, .. } => {
            pure_prefix_symbol(op)?;
            // As for an infix: `-f()` is reported too (#18973).
            render_source(expr)
        }
        _ => None,
    }
}

/// Approximate the source text of a useless expression, for an operator
/// expression whose own text the warning cannot read back.
// ast-walkers: allow -- renders an operator expression back to source text
fn render_source(expr: &Expr) -> Option<String> {
    match expr {
        Expr::Grouped(inner) | Expr::PositionalPair(inner) => render_source(inner),
        Expr::Literal(lit) => match lit.view() {
            crate::ast::LitView::Str(s) => Some(format!("\"{}\"", s)),
            _ => describe_literal(lit).map(|d| d.rsplit(' ').next().unwrap_or("").to_string()),
        },
        Expr::LiteralSrc(_, src) => Some(src.to_string()),
        Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_) => expr.sigiled_var_name(),
        Expr::BareWord(s) => Some(s.clone()),
        // A call spelled with parentheses: `f()`, `f(1, 2)` (#18973).
        Expr::Call {
            name,
            args,
            listop: false,
            ..
        } => Some(format!(
            "{}({})",
            name.resolve(),
            args.iter()
                .filter(|arg| !is_callsite_line_marker(arg))
                .map(render_source)
                .collect::<Option<Vec<_>>>()?
                .join(", ")
        )),
        Expr::BracketArray(elems, _) => Some(format!(
            "[{}]",
            elems
                .iter()
                .map(render_source)
                .collect::<Option<Vec<_>>>()?
                .join(", ")
        )),
        Expr::Unary {
            op, expr: inner, ..
        } => {
            let sym = pure_prefix_symbol(op)?;
            Some(format!("{}{}", sym, render_source(inner)?))
        }
        Expr::Binary {
            left, op, right, ..
        } => {
            let sym = pure_op_symbol(op)?;
            let l = render_source(left)?;
            let r = render_source(right)?;
            Some(format!("{} {} {}", l, sym, r))
        }
        _ => None,
    }
}
