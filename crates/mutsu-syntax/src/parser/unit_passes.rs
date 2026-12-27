//! The parser's passes over a finished compilation unit, run one top-level
//! statement at a time (ADR-15760 §7.2 (b), slice 2d).
//!
//! Each pass that used to walk the whole unit after the parse keeps its state
//! across the unit's top-level statements instead, so it can run as each
//! statement is committed: [`UnitPasses::commit`] takes one statement, and
//! the parser's `settle_unit` settles what only the whole unit decides (which
//! diagnostic wins, the value-tail exemption of the sink analysis, the soft
//! sorries a `CHECK` phaser defers). The result is the one the whole-unit walks
//! gave: every pass visits the statements in source order, and a statement's
//! result depends only on it and the statements before it.

use std::cell::Cell;

use crate::ast::Stmt;
use crate::ast::parse_failure::ParseFailure;
use crate::ast_visit::Visit;

use super::fatal_worries::{self, Kind, PragmaScopes, Worry};
use super::outer_redecl::{ScopeDiagnostic, UnitScan};
use super::sink_bodies;
use super::sink_warn;
use super::whenever_scope::WheneverScope;

/// A parse warning as `PARSE_WARNINGS` holds it.
type Warning = (Option<String>, String);

/// A sink warning with the place it points at, by which a unit's are sorted.
type Placed = (sink_bodies::Position, Warning);

/// The per-unit passes of one parse, fed its top-level statements in order.
pub(super) struct UnitPasses {
    whenever: WheneverScope,
    redecl: UnitScan,
    /// `None` for a parse whose sink warnings are suppressed.
    sink: Option<UnitSink>,
    /// A top-level `CHECK` phaser defers the grammar's soft sorries.
    has_check: bool,
    /// The unit is not in the body of a class: a file, or an `EVAL` outside
    /// of every class.
    takes_no_methods: bool,
}

impl UnitPasses {
    // Cost: O(1).
    pub(super) fn new(value_tail: bool, suppress_sink: bool, takes_no_methods: bool) -> Self {
        UnitPasses {
            whenever: WheneverScope::default(),
            redecl: UnitScan::new(),
            sink: (!suppress_sink).then(|| UnitSink::new(value_tail)),
            has_check: false,
            takes_no_methods,
        }
    }

    /// Run the passes on each of the unit's top-level statements, in order.
    // Cost: O(n·d), n = size of the unit, d = its lexical scope depth.
    pub(super) fn commit_all(&mut self, stmts: &mut Vec<Stmt>) {
        super::heredoc_hoist::hoist(stmts);
        // An `EVAL` unit's value statement is known up front: its mainline
        // sink walk would only build warnings to drop (#22586).
        let tail = self
            .sink
            .as_ref()
            .filter(|sink| sink.value_tail)
            .and_then(|_| crate::ast::last_value_stmt_index(stmts, crate::ast::TailSkip::Markers));
        for (i, stmt) in stmts.iter_mut().enumerate() {
            self.commit(stmt, tail == Some(i));
        }
    }

    /// Run the passes on the unit's next top-level statement; `value_tail`
    /// marks an `EVAL` unit's value statement.
    // Cost: O(s·d), s = size of the statement, d = its lexical scope depth.
    fn commit(&mut self, stmt: &mut Stmt, value_tail: bool) {
        // ADR-0033 Phase 2: classify every `*` leaf as a value or a priming
        // argument; the CORE type fold (ADR-0115) rides the same walk.
        crate::whatever_curry::mark::mark_program(std::slice::from_mut(stmt));
        // `use trace` hooks hold their statement's source offset until the
        // unit's statement attempts before them are known.
        super::stmt::trace::number_statements_so_far(stmt);
        self.has_check |= matches!(
            stmt,
            Stmt::Phaser {
                kind: crate::ast::PhaserKind::Check,
                ..
            }
        );
        self.whenever.visit_stmt(stmt);
        self.redecl.scan(stmt);
        if let Some(sink) = &mut self.sink {
            sink.statement(stmt, value_tail);
        }
    }

    /// The line of the first `whenever` outside a `supply` / `react` block.
    // Cost: O(1).
    pub(super) fn whenever_out_of_scope(&self) -> Option<i64> {
        self.whenever.found()
    }

    /// The unit ended: settle what the scope walk could only decide at its
    /// end (heredoc bodies still waiting, scopes still open).
    // Cost: as `UnitScan::finish`.
    pub(super) fn finish_scopes(&mut self) {
        self.redecl.finish();
    }

    /// The first scope diagnostic of `outer_redecl`.
    // Cost: O(1).
    pub(super) fn scope_diagnostic(&self) -> Option<&ScopeDiagnostic> {
        self.redecl.found()
    }

    /// Whether a top-level `CHECK` phaser was committed.
    // Cost: O(1).
    pub(super) fn has_check(&self) -> bool {
        self.has_check
    }

    /// Publish the warnings of a unit whose parse succeeded: the variables
    /// declared twice, the `multi` candidates that tie, then the sink warnings.
    /// Under `use fatal` they are the unit's compile error instead, which is
    /// returned. `no worries` drops those of its scope.
    // Cost: O(w·l), w = warnings found, l = length of the line each is on; with
    // a warning also O(n), n = size of the unit.
    pub(super) fn publish_warnings(mut self, stmts: &[Stmt]) -> Option<ParseFailure> {
        let mut redeclared = self.redecl.take_worries();
        let mut tied = self.redecl.take_equivalent_multis();
        let mut useless = super::useless_has::take(self.takes_no_methods);
        useless.extend(super::noted_worries::take());
        useless.sort_by_key(|worry| worry.at);
        let mut sunk = self.sink.map(UnitSink::into_warnings).unwrap_or_default();
        if !(redeclared.is_empty() && tied.is_empty() && sunk.is_empty() && useless.is_empty()) {
            let fatal = PragmaScopes::of("fatal", stmts);
            let all = sunk
                .iter()
                .map(sunk_worry)
                .chain(redeclared.iter().map(redeclaration))
                .chain(tied.iter().map(equivalent_multi))
                .chain(useless.iter().cloned());
            let (errors, worries): (Vec<_>, Vec<_>) =
                all.partition(|worry| fatal.state(worry) == Some(true));
            if !errors.is_empty() {
                return fatal_worries::failure(errors, &worries);
            }
            let worries = PragmaScopes::of("worries", stmts);
            sunk.retain(|warning| worries.state(&sunk_worry(warning)) != Some(false));
            useless.retain(|worry| worries.state(worry) != Some(false));
            tied.retain(|worry| worries.state(&equivalent_multi(worry)) != Some(false));
            redeclared.retain(|worry| worries.state(&redeclaration(worry)) != Some(false));
        }
        for worry in redeclared {
            super::add_parse_worry(
                format!("Redeclaration of symbol '{}'.", worry.symbol),
                worry.line,
                super::primary::span_text::here_pointer(worry.at),
            );
        }
        for worry in useless {
            super::add_parse_worry(
                worry.message.replace('\n', "\n    "),
                worry.line,
                super::primary::span_text::here_pointer(worry.at),
            );
        }
        for worry in tied {
            super::add_parse_worry(
                worry
                    .message
                    .replace('\n', "\n    ")
                    .replace("    \t", "\t    "),
                worry.line,
                super::primary::span_text::here_pointer(worry.at),
            );
        }
        let warnings = sunk.into_iter().map(|(_, warning)| warning);
        super::PARSE_WARNINGS.with(|w| w.borrow_mut().extend(warnings));
        None
    }
}

/// A name declared again as the worry it is.
// Cost: O(l), l = length of the name.
fn redeclaration(worry: &super::outer_redecl::RedeclarationWorry) -> Worry {
    Worry {
        message: format!("Redeclaration of symbol '{}'.", worry.symbol),
        line: worry.line,
        at: worry.at,
        kind: Kind::Redeclared(worry.symbol.clone()),
    }
}

/// Two `multi sub` candidates that tie as the worry they are.
// Cost: O(m), m = the message's length.
fn equivalent_multi(worry: &super::outer_redecl::EquivalentMulti) -> Worry {
    Worry {
        message: worry.message.clone(),
        line: worry.line,
        at: worry.at,
        kind: Kind::Plain,
    }
}

/// A held sink warning as the worry it reports.
// Cost: O(m), m = the warning's length.
fn sunk_worry(((line, at), (_, text)): &Placed) -> Worry {
    // `WORRY_HEADER`, the message, then where it is.
    let text = text.strip_prefix(super::WORRY_HEADER).unwrap_or(text);
    let message = text.rfind("\n    at ").map_or(text, |end| &text[..end]);
    Worry {
        message: message.trim_start().replace("\n    ", "\n"),
        line: *line,
        at: *at,
        kind: Kind::Plain,
    }
}

/// The "Useless use of ... in sink context" analysis of the unit's mainline
/// statement list (`sink_warn`), statement by statement. Its warnings are
/// held until the unit is settled, then published in source order together
/// with those of the bodies nested in it (`sink_bodies`).
struct UnitSink {
    /// An `EVAL` unit: its last real statement is its value, not sunk.
    value_tail: bool,
    /// The value statement was named when it was committed, so what is
    /// pending at the end came from inside its blocks.
    value_known: bool,
    line: Cell<i64>,
    bodies: sink_bodies::BodyScan,
    /// The scalar the statement before this one declared (see
    /// `sink_warn::is_decl_value_head`).
    declared: Option<String>,
    walked: Vec<Placed>,
    /// For a value-tail unit: the mainline warnings of the last real
    /// statement so far, and of the markers after it.
    pending: Vec<Placed>,
    after_pending: Vec<Placed>,
    nested: Vec<Placed>,
}

impl UnitSink {
    // Cost: O(1).
    fn new(value_tail: bool) -> Self {
        UnitSink {
            value_tail,
            value_known: false,
            line: Cell::new(1),
            bodies: sink_bodies::BodyScan::new(),
            declared: None,
            walked: Vec::new(),
            pending: Vec::new(),
            after_pending: Vec::new(),
            nested: Vec::new(),
        }
    }

    // Cost: O(s), s = size of the statement (plus the sink walk of each gather
    // and do-block body in it).
    fn statement(&mut self, stmt: &Stmt, value_tail: bool) {
        sink_bodies::forget_sunk_values();
        let mainline = sink_bodies::capture(|| {
            if value_tail {
                // The value statement is not sunk, what precedes the value in
                // its blocks is.
                sink_warn::skip_statement();
                sink_bodies::walk_value_stmt(stmt, &self.line);
            } else if self.value_tail {
                // A `when` that is not last still leaves the unit with its value.
                if let Some(clause) = sink_bodies::when_clause(stmt) {
                    sink_warn::skip_statement();
                    sink_bodies::walk_value_body(clause, &self.line);
                } else {
                    sink_warn::walk_stmt(stmt, false, &self.line);
                }
            } else {
                self.walk_listed(stmt);
            }
        });
        self.value_known |= value_tail;
        if !self.value_tail {
            self.walked.extend(mainline);
        } else if crate::ast::TailSkip::Markers.skips(stmt) {
            self.after_pending.extend(mainline);
        } else {
            self.walked.append(&mut self.pending);
            self.walked.append(&mut self.after_pending);
            self.pending = mainline;
        }
        self.declared = sink_warn::declared_scalar(stmt).map(str::to_owned);
        // The rest of the file is the body of a `unit` package, whose last
        // statement is its value.
        self.value_tail |= is_unit_package(stmt);
        let bodies = &mut self.bodies;
        self.nested
            .extend(sink_bodies::capture(|| bodies.visit_stmt(stmt)));
    }

    /// One statement of the mainline list (`sink_warn`'s list walk): a
    /// declaration's trailing value list warns for its items only.
    // Cost: O(s), s = size of the statement.
    fn walk_listed(&self, stmt: &Stmt) {
        if let Stmt::Expr(crate::ast::Expr::ArrayLiteral(elems)) = stmt
            && sink_warn::decl_value_head(elems)
                .is_some_and(|head| self.declared.as_deref() == Some(head))
        {
            for e in &elems[1..] {
                sink_warn::warn_expr_sink(e, false, self.line.get());
            }
            return;
        }
        sink_warn::walk_stmt(stmt, false, &self.line);
    }

    /// The warnings held, in source order.
    // Cost: O(w log w), w = warnings held.
    fn into_warnings(mut self) -> Vec<Placed> {
        if !self.value_tail || self.value_known {
            self.walked.append(&mut self.pending);
        }
        self.walked.append(&mut self.after_pending);
        self.walked.append(&mut self.nested);
        self.walked.sort_by_key(|(position, _)| *position);
        self.walked
    }
}

/// Whether `stmt` is a `unit module M;` / `unit class C;` header.
// Cost: O(1).
fn is_unit_package(stmt: &Stmt) -> bool {
    matches!(
        stmt,
        Stmt::Package { is_unit: true, .. } | Stmt::ClassDecl { is_unit: true, .. }
    )
}
