//! Declarator doc attachment: the parser, not a source re-scan, decides which
//! declaration a `#|` / `#=` comment documents (ADR-0136).
//!
//! Everything is keyed by source offset, so backtracking and memoization
//! cannot disturb it (a recorded fact is a fact about the source text,
//! recorded again identically by every parse that reaches it):
//!
//! 1. `ws` reports every declarator comment it skips ([`note_comment`]). A
//!    `#|` remembers the offset of the token that follows it.
//! 2. Each declarator parser, once it has parsed its declaration, records
//!    the declaration's extent ([`attach_stmt`], [`attach_anon`],
//!    [`attach_param`]): where it starts, where it ends, and how far past its
//!    end a `#=` still documents it (one `;`, `,` or invocant `:`, then
//!    whitespace).
//! 3. When the compilation unit is parsed, [`finish_unit`] hands out the
//!    comments, as Rakudo does:
//!    - a `#|` documents the next declaration to start after it -- wherever
//!      that is, so `#| doc` above `my $x = anon sub {}` documents the
//!      variable, while `my $x = #| doc\n anon sub {}` and `#| doc\n is sub
//!      {}, ...` document the sub;
//!    - a block (`if 1 { }`, `-> $x { }`, `do { }`) is a declaration too. It
//!      is declared where it starts and once more where it ends, so a `#=`
//!      after `my $x = { 1 };` documents the block and not `$x`;
//!    - a `#=` documents the declaration that started last before it among
//!      those whose extent (or the whitespace after it) it lies in, so in
//!      `class C {\n#= doc\n has $.a; #= attr\n}` the first comment is
//!      `C`'s and the second `$!a`'s. An enum or a subset is declared at its
//!      end: a `#=` in its text is not its own, and a `#|` there is, unless
//!      another declaration starts after it in that text.
//!
//!    Variables are declarations too: they take their comments (so no later
//!    declaration does), though nothing reads a variable's documentation yet.
//!    It then names every documented declaration by the structure the parse
//!    recorded -- its enclosing packages, its multi candidate index, its
//!    owning routine -- and fills the documentation slots of anonymous code
//!    nodes.
//!
//! Recording is switched off for a unit whose source contains no `#|`/`#=`
//! at all, so an ordinary parse pays one substring search.

mod lines;
mod resolve;
mod site;

use site::stmt_ident;

use std::cell::RefCell;
use std::collections::{BTreeMap, BTreeSet};

use super::helpers::ws;
use super::primary::source_offset;
use crate::ast::{Expr, ParamDef, Stmt};
use crate::decl_doc::{DocComment, DocSlot};

/// A `#|` or `#=` comment the parser skipped.
struct Comment {
    trailing: bool,
    text: String,
    /// The text as written, which RakuAST keeps: a bracketed comment's
    /// contents verbatim, a line comment's text after one space.
    raw: String,
    /// For a `#|`: the source offset of the token after it (and after any
    /// further comments). `usize::MAX` until the `ws` call that skipped it
    /// reaches that token.
    next_token: usize,
    /// The source offset just past the comment's text (its line break left
    /// out).
    end: usize,
    /// The lines the comment starts and ends on.
    line: i64,
    end_line: i64,
}

/// What a declaration is, as far as naming its documentation needs.
#[derive(Clone, Debug)]
pub(in crate::parser) enum SiteIdent {
    /// class/role/grammar/module/package (`container`), or enum/subset.
    Package {
        name: String,
        container: bool,
        is_role: bool,
    },
    Routine {
        name: String,
        /// `Method` / `Submethod`; `None` for a sub.
        callable: Option<&'static str>,
        multi: bool,
        proto: bool,
        /// The line the declaration starts on: a same-named routine of
        /// another scope is told apart by it (`DocComment::line`), and so
        /// are the parameters of the two.
        line: usize,
    },
    GrammarRule {
        name: String,
        /// As a routine's.
        line: usize,
    },
    Attr {
        /// `$!name`, `@!name`, ...
        sigiled: String,
        /// Whether a default follows the declaration proper.
        initialized: bool,
    },
    Param {
        /// `$name`, or a bare sigil for an anonymous parameter.
        sigiled: String,
    },
    Anon {
        block: bool,
        callable: Option<&'static str>,
        return_type: Option<String>,
        /// The node's documentation slot, filled by [`finish_unit`].
        slot: DocSlot,
    },
    /// A variable: takes the comments that document it, reports nothing.
    /// `initialized`: declared before the text of its initializer. `behind`: a
    /// constant or a sigilless name, declared behind it, so that a `#|` ahead
    /// of it documents what the initializer declares first.
    Variable { initialized: bool, behind: bool },
}

/// One declaration the parse recorded, keyed by its start offset.
struct Site {
    end: usize,
    /// End of the whitespace after the declaration in which a `#=` still
    /// documents it.
    claim_end: usize,
    ident: SiteIdent,
    /// Where a `#=` may still sit, by line (see [`lines::SiteLines`]).
    lines: lines::SiteLines,
}

struct Table {
    /// Source length: a `unit` package extends to it.
    len: usize,
    comments: BTreeMap<usize, Comment>,
    /// `#|` comments whose following token is not known yet.
    pending_leading: Vec<usize>,
    sites: BTreeMap<usize, Site>,
    /// Where the conditions of subsets start (`subset S of T where <HERE>`).
    conditions: BTreeSet<usize>,
}

thread_local! {
    /// One entry per compilation-unit parse in progress (nested parses —
    /// a BEGIN-time EVAL, a module load — push their own). `None` when the
    /// unit has no declarator comments.
    static TABLES: RefCell<Vec<Option<Table>>> = const { RefCell::new(Vec::new()) };
    /// The documented declarations of the unit parsed last.
    static LAST_UNIT_DOCS: RefCell<Vec<DocComment>> = const { RefCell::new(Vec::new()) };
}

/// Pops the unit's table when its parse ends, however it ends.
pub(in crate::parser) struct UnitGuard;

impl Drop for UnitGuard {
    fn drop(&mut self) {
        TABLES.with(|t| t.borrow_mut().pop());
    }
}

/// Start collecting declarator docs for the compilation unit `source`.
pub(in crate::parser) fn begin_unit(source: &str) -> UnitGuard {
    let table = (source.contains("#|") || source.contains("#=")).then(|| Table {
        len: source.len(),
        comments: BTreeMap::new(),
        pending_leading: Vec::new(),
        sites: BTreeMap::new(),
        conditions: BTreeSet::new(),
    });
    TABLES.with(|t| t.borrow_mut().push(table));
    LAST_UNIT_DOCS.with(|d| d.borrow_mut().clear());
    UnitGuard
}

/// A nested best-effort parse of another buffer: record nothing until the
/// guard drops.
pub(in crate::parser) fn mute_unit() -> UnitGuard {
    TABLES.with(|t| t.borrow_mut().push(None));
    UnitGuard
}

/// Whether the unit being parsed records declarator docs at all.
pub(in crate::parser) fn active() -> bool {
    TABLES.with(|t| matches!(t.borrow().last(), Some(Some(_))))
}

fn with_table<R>(f: impl FnOnce(&mut Table) -> R) -> Option<R> {
    TABLES.with(|t| t.borrow_mut().last_mut().and_then(Option::as_mut).map(f))
}

/// The documented declarations of the compilation unit parsed last, in source
/// order. Taken by the runtime to build `.WHY` and `$=pod`.
/// Whether the last unit left no declarator docs behind.
// Cost: O(1).
pub fn unit_docs_is_empty() -> bool {
    LAST_UNIT_DOCS.with(|d| d.borrow().is_empty())
}

pub fn take_unit_docs() -> Vec<DocComment> {
    LAST_UNIT_DOCS.with(|d| std::mem::take(&mut *d.borrow_mut()))
}

/// Snapshot docs for the in-flight unit without consuming the runtime's copy.
pub fn clone_unit_docs() -> Vec<DocComment> {
    LAST_UNIT_DOCS.with(|d| d.borrow().clone())
}

/// Put back docs taken with [`take_unit_docs`] (a precompiled unit replays
/// the ones its parse produced).
pub fn set_unit_docs(docs: Vec<DocComment>) {
    LAST_UNIT_DOCS.with(|d| *d.borrow_mut() = docs);
}

/// Split a declarator comment at the start of `input` into its kind and text.
/// Returns `(trailing, text)`; `None` when `input` is an ordinary comment:
/// `#|`/`#=` must be followed by horizontal whitespace (the line form) or an
/// opening bracket (the `block` form, which `ws` recognized and whose extent
/// `after` gives), as in Rakudo, so `#====` and `#|x` are plain comments.
fn comment_text(input: &str, after: &str, block: bool) -> Option<(bool, String, String)> {
    let trailing = input.starts_with("#=");
    if !trailing && !input.starts_with("#|") {
        return None;
    }
    let body = &input[2..input.len() - after.len()];
    let raw = if block {
        // Strip the opening and closing bracket runs.
        let open = body.chars().next()?;
        let run = body.chars().take_while(|&c| c == open).count();
        let inner = body.get(run * open.len_utf8()..)?;
        inner.get(..inner.len().checked_sub(run * open.len_utf8())?)?
    } else if body.starts_with([' ', '\t']) {
        body.trim_end_matches(['\n', '\r']).get(1..)?
    } else {
        return None;
    };
    let text = crate::decl_doc::normalize_doc_text(raw);
    (!text.is_empty()).then(|| (trailing, text, raw.to_string()))
}

/// Record a declarator comment `ws` skipped: `input` starts at the `#`,
/// `after` is the input after the comment, `block` tells the bracketed form
/// from the line form. Returns true for a `#|`, whose following token
/// [`note_next_token`] must then supply.
pub(in crate::parser) fn note_comment(input: &str, after: &str, block: bool) -> bool {
    if !active() {
        return false;
    }
    let Some((trailing, text, raw)) = comment_text(input, after, block) else {
        return false;
    };
    let Some(at) = source_offset(input) else {
        return false;
    };
    let written = &input[..input.len() - after.len()];
    let end = at + written.trim_end().len();
    let (line, end_line) = lines::comment_lines(input, written);
    with_table(|t| {
        if let std::collections::btree_map::Entry::Vacant(slot) = t.comments.entry(at) {
            slot.insert(Comment {
                trailing,
                text,
                raw,
                next_token: usize::MAX,
                end,
                line,
                end_line,
            });
            if !trailing {
                t.pending_leading.push(at);
            }
        }
    });
    !trailing
}

/// `ws` stopped at `input`, the token after the `#|` comments it noted.
pub(in crate::parser) fn note_next_token(input: &str) {
    let Some(at) = source_offset(input) else {
        return;
    };
    with_table(|t| {
        for pending in std::mem::take(&mut t.pending_leading) {
            if let Some(comment) = t.comments.get_mut(&pending) {
                comment.next_token = at;
            }
        }
    });
}

/// End of the whitespace after a declaration ending at `end` in which a `#=`
/// still documents it: past one `;` or `,` (`has $.a; #= doc`,
/// `Str $p, #= doc`) or an invocant marker (`$self: #= doc`).
fn claim_end(end: &str) -> &str {
    let after_ws = |s| ws(s).map_or(s, |(r, _)| r);
    let r = after_ws(end);
    match r.as_bytes().first() {
        Some(b';' | b',') => after_ws(&r[1..]),
        Some(b':') if r[1..].starts_with(char::is_whitespace) => after_ws(&r[1..]),
        _ => r,
    }
}

/// Record the declaration spanning `start..end` (to the end of the source
/// when `extends_to_eof`).
fn attach(start: &str, end: &str, ident: SiteIdent, extends_to_eof: bool) {
    // How far a `#=` after a block reaches is a matter of lines, not of the
    // text in between (see `resolve::block_owner`).
    let claims_trailing = !matches!(ident, SiteIdent::Anon { block: true, .. });
    attach_claiming(start, end, ident, extends_to_eof, claims_trailing);
}

/// [`attach`], saying whether a `#=` in the whitespace after the
/// declaration (past one `;`/`,`, see [`claim_end`]) still documents it.
fn attach_claiming(
    start: &str,
    end: &str,
    ident: SiteIdent,
    extends_to_eof: bool,
    claims_trailing: bool,
) {
    let (Some(s), Some(e)) = (source_offset(start), source_offset(end)) else {
        return;
    };
    let claim = if claims_trailing {
        source_offset(claim_end(end)).unwrap_or(e)
    } else {
        e
    };
    let lines = lines::SiteLines::of(start, end, &ident, extends_to_eof);
    with_table(|t| {
        let e = if extends_to_eof { t.len } else { e };
        t.sites.insert(
            s,
            Site {
                end: e,
                claim_end: claim.max(e),
                ident,
                lines,
            },
        );
    });
}

/// The condition of a subset starts at `input`: the subset is declared there,
/// so a `#=` inside or behind the condition documents it.
// Cost: O(log c), c = conditions noted so far.
pub(in crate::parser) fn note_subset_condition(input: &str) {
    if let Some(at) = source_offset(input) {
        with_table(|t| t.conditions.insert(at));
    }
}

/// A statement parsed from `start` to `end`: record it if it is a declaration.
/// A unit-scoped declaration (`unit module M;`) extends to the end of the
/// source, so `extends_to_eof` is forced for it.
pub(in crate::parser) fn attach_stmt(start: &str, end: &str, stmt: &Stmt) {
    if !active() {
        return;
    }
    if let Some((mut ident, unit)) = stmt_ident(stmt) {
        if let SiteIdent::Routine { line, .. } | SiteIdent::GrammarRule { line, .. } = &mut ident {
            *line =
                usize::try_from(crate::parser::primary::current_line_number(start)).unwrap_or(0);
        }
        attach(start, end, ident, unit);
    }
}

/// `unit class`/`unit role`/`unit grammar`: the declaration's extent is the
/// rest of the compilation unit, parsed after it.
pub(in crate::parser) fn attach_unit_stmt(start: &str, stmt: &Stmt) {
    if !active() {
        return;
    }
    if let Some((ident, _)) = stmt_ident(stmt) {
        attach(start, start, ident, true);
    }
}

/// An anonymous routine or block term parsed from `start` to `end`: record
/// it, and give the node the documentation slot [`finish_unit`] fills; the
/// compiler carries it to the code object, where `.WHY` reads it.
pub(in crate::parser) fn attach_anon(start: &str, end: &str, expr: &mut Expr) {
    // Checked before `active()`: this runs for every primary term parsed.
    // A `class { }` / `role { }` term is a package as its statement form is:
    // its attributes and methods are filed under it.
    if let Expr::DoStmt(stmt) = expr
        && matches!(**stmt, Stmt::ClassDecl { .. } | Stmt::RoleDecl { .. })
    {
        attach_stmt(start, end, stmt);
        return;
    }
    if !matches!(expr, Expr::AnonSub { .. } | Expr::AnonSubParams { .. }) || !active() {
        return;
    }
    let slot = DocSlot::pending();
    let ident = match expr {
        Expr::AnonSub { is_block, doc, .. } => {
            *doc = slot.clone();
            SiteIdent::Anon {
                block: *is_block,
                callable: None,
                return_type: None,
                slot,
            }
        }
        Expr::AnonSubParams {
            return_type,
            declarator,
            custom_traits,
            ..
        } => {
            custom_traits.set_doc_slot(slot.clone());
            SiteIdent::Anon {
                block: !declarator.is_routine(),
                callable: match declarator {
                    crate::ast::RoutineDeclarator::Method => Some("Method"),
                    crate::ast::RoutineDeclarator::Submethod => Some("Submethod"),
                    _ => None,
                },
                return_type: return_type.clone(),
                slot,
            }
        }
        _ => return,
    };
    attach(start, end, ident, false);
}

/// The block of a statement or of a statement prefix (`if 1 { }`, `try { }`),
/// written from `start` (its `{`, or the `->` of its parameters) to `end`.
/// A block that is a term of its own is recorded by [`attach_anon`], which
/// has a node to document.
// Cost: O(n), n = length of the block; O(1) in a unit without such comments.
pub(in crate::parser) fn attach_block(start: &str, end: &str) {
    if !active() {
        return;
    }
    let recorded = source_offset(start)
        .is_none_or(|at| with_table(|t| t.sites.contains_key(&at)).unwrap_or(true));
    if recorded {
        return;
    }
    let ident = SiteIdent::Anon {
        block: true,
        callable: None,
        return_type: None,
        slot: DocSlot::default(),
    };
    attach(start, end, ident, false);
}

/// [`attach_block`] for a block with parameters, written from `arrow`: its `{`
/// at `brace` declares nothing by itself.
// Cost: O(n), n = length of the block.
pub(in crate::parser) fn attach_pointy_block(arrow: &str, brace: &str, end: &str) {
    if !active() {
        return;
    }
    if arrow.len() != brace.len()
        && let Some(at) = source_offset(brace)
    {
        with_table(|t| t.sites.remove(&at));
    }
    attach_block(arrow, end);
}

/// A signature parameter parsed from `start` to `end`.
pub(in crate::parser) fn attach_param(start: &str, end: &str, param: &ParamDef) {
    if !active() {
        return;
    }
    let (sigil, name) = crate::ast::param_display::sigil_and_name(param);
    let sigiled = format!("{sigil}{name}");
    // Rakudo lets a `#=` document the parameter only right after its
    // variable (`$a #= doc`, `Int $a? #= doc`) or after the `,` that ends it.
    // After a default, a `where` or a trait with no `,` in between
    // (`$a = 1 #= doc\n)`), and after a sigilless `\a` either way, the
    // comment documents the routine instead (#10953).
    let decorated =
        param.default.is_some() || param.where_constraint.is_some() || !param.traits.is_empty();
    // The parameter parser hands back its input past the trailing whitespace,
    // so a `#=` there sits inside `start..end`; cut the extent where it starts.
    let end = lines::trailing_doc_start(start, end).unwrap_or(end);
    // The `,` must come before the comment: `$a = 1 #= doc\n, $b` documents
    // the routine.
    let after_comma = end.trim_start().starts_with(',');
    let claims_trailing = !param.sigilless && (after_comma || !decorated);
    attach_claiming(
        start,
        end,
        SiteIdent::Param { sigiled },
        false,
        claims_trailing,
    );
}

/// Name every documented declaration of the unit being parsed and publish
/// them for [`take_unit_docs`].
pub(in crate::parser) fn finish_unit() {
    let docs = with_table(|t| {
        resolve::drop_blocks_of_types(&mut t.sites);
        resolve::resolve(t)
    })
    .unwrap_or_default();
    LAST_UNIT_DOCS.with(|d| *d.borrow_mut() = docs);
}

/// This module's per-unit thread-locals, for [`crate::parser::unit_state::suspend`].
// Cost: O(1).
pub(in crate::parser) fn suspend_unit_state(unit: &mut crate::parser::unit_state::SuspendedUnit) {
    unit.take(&TABLES, Vec::new());
    unit.take(&LAST_UNIT_DOCS, Vec::new());
}
