use crate::ast::Stmt;
use crate::parser;
use crate::value::RuntimeError;

/// Parse source code as a *nested* sub-parse (EVAL, an embedded `{...}` block in
/// a regex, a prelude injection, a `.AST` round-trip, ...).
///
/// The `use vX` pragma is lexical to a compilation unit, so a nested parse must
/// not leave its own language version behind: `parse_program` resets the parser
/// global to the 6.d default and then adopts whatever pragma `input` declares,
/// which would silently downgrade the enclosing program. A single
/// `EVAL('sprintf("%b",1)')` in a `use v6.e.PREVIEW` file used to drop every
/// later version-gated behavior (sprintf flag semantics, submethod dispatch,
/// grammar `.parse` Failure, ...) back to 6.d.
///
/// Returns `(statements, Option<finish_content>)`.
pub(crate) fn parse_source(input: &str) -> Result<(Vec<Stmt>, Option<String>), RuntimeError> {
    let saved_language_version = parser::current_language_version();
    let result = parser::parse_program(input);
    parser::set_current_language_version(&saved_language_version);
    result
}

/// [`parse_source`] without the finalization: the parser's own tree, read by
/// `.AST` (inside `term_origins::Wanted`, with its spellings) or finalized by the
/// caller.
pub(crate) fn parse_source_unfinalized(
    input: &str,
) -> Result<(Vec<Stmt>, Option<String>), RuntimeError> {
    let saved_language_version = parser::current_language_version();
    let result = parser::parse_program_unfinalized(input);
    parser::set_current_language_version(&saved_language_version);
    result
}

/// Parse an internal expression *fragment* re-parsed while the program is
/// already running (a parametric role's type argument, ...).
///
/// Like [`parse_source`] for language-version handling, but the fragment is not
/// a compilation unit: its statements are not in mainline sink context, so it
/// raises no "Useless use of ... in sink context" warnings of its own, and it
/// leaves the enclosing unit's already-collected warnings intact.
pub(crate) fn parse_fragment(input: &str) -> Result<(Vec<Stmt>, Option<String>), RuntimeError> {
    let saved_language_version = parser::current_language_version();
    let result = parser::parse_fragment(input);
    parser::set_current_language_version(&saved_language_version);
    result
}

/// Parse source code as a compilation unit whose body is about to run: the main
/// program, a `use`d module, a `require`d file. Unlike `parse_source` this keeps
/// the unit's own `use vX` pragma in effect, because the statements that follow
/// execute under it. Callers that load a *nested* unit (`load_module`) restore
/// their own version once the unit's mainline has finished.
///
/// The parsed unit runs as `rakuast::frontend::finish_unit` finalizes it (ADR-15760; see
/// `rakuast::frontend`).
///
/// `#[inline(never)]` keeps this a symbol: `scripts/frontend-cost.sh` toggles callgrind
/// collection on it to measure the frontend's instruction count (ADR-15334 §3.2).
#[inline(never)]
pub(crate) fn parse_compilation_unit_of(
    input: &str,
) -> Result<(Vec<Stmt>, Option<String>), RuntimeError> {
    let (stmts, finish) = parse_retaining_unit_syntax(input, || {
        parser::parse_program_unfinalized(input)
    })?;
    Ok((crate::rakuast::frontend::finish_unit(stmts)?, finish))
}

/// Run `parse`, the unfinalized parse of the unit `input`, and when it is
/// the executing unit's own parse (`capturing_unit_syntax`), retain its
/// source-syntax tree for `$*CU` and return the executable copy without
/// source spellings. The caller finalizes the result.
// Cost: the parse, plus O(n) to retain and strip a captured tree, n = its size.
pub(crate) fn parse_retaining_unit_syntax(
    input: &str,
    parse: impl FnOnce() -> Result<(Vec<Stmt>, Option<String>), RuntimeError>,
) -> Result<(Vec<Stmt>, Option<String>), RuntimeError> {
    // `BEGIN` is an ASCII grammar token. Its parse-time execution can replace
    // written syntax, so it still uses the source conversion path. An import
    // stays in the parser tree; the typed AST check in `publish_parsed_unit`
    // is the final gate.
    let capture = crate::unit_source_text::capturing_unit_syntax(input) && !input.contains("BEGIN");
    let _spellings = capture.then(crate::parser::term_origins::Wanted::enter);
    let (mut stmts, finish) = parse()?;
    if capture {
        crate::unit_source_text::publish_parsed_unit(input, &stmts);
        crate::rakuast::frontend::strip_execution_spellings(&mut stmts);
    }
    // Finalization can parse generated fragments (notably regex arguments).
    // Those fragments belong only to the executable tree, after the source
    // tree has been retained.
    drop(_spellings);
    Ok((stmts, finish))
}

/// Parse a quote-construct body under `qq` (double-quote) interpolation rules,
/// producing the expression that yields the interpolated string.
///
/// This is the ONE implementation of the interpolation grammar — variables with
/// their postcircumfixes (`$x`, `$0`, `$<name>`, `@a[1]`, `%h{$/}`), embedded
/// `{ ... }` code blocks (including one adjacent to literal text, `d{lc $0}`),
/// and the full backslash-escape set. Callers that need `qq` semantics for a
/// body that is not lexically a `"..."` literal (notably the `s///` / `S///`
/// replacement, which Raku also treats as a `qq` quote) must come through here
/// rather than growing a second, partial interpolator.
pub(crate) fn parse_qq_interpolation(
    content: &str,
) -> Result<crate::ast::Expr, crate::value::RuntimeError> {
    parser::interpolate_qq_content(content)
}
