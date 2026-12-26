//! Where a routine declaration was written below its statement (ADR-10723
//! Stage 2): its name, its signature and its block.

use crate::ast::parsed::{PackageSpans, RoutineSpans, TraitSpans};
use crate::ast::{ParamDef, SrcSpan, Stmt};

/// The positions of a routine whose name is at `name`, whose parameters (when
/// it has parentheses) run from the first to the second text of `signature`
/// (a `--> Type` return part included), and whose `{` is at `brace`, its
/// source ending at `rest`; `traits` are where its traits were written.
// Cost: O(s + n), s = statements of `body`, n = length of the signature.
pub fn routine_spans(
    name: SrcSpan,
    signature: Option<(&str, &str)>,
    params: &[ParamDef],
    traits: Vec<TraitSpans>,
    brace: &str,
    rest: &str,
    body: &[Stmt],
) -> Option<Box<RoutineSpans>> {
    let (signature, returns) = match signature {
        None => (SrcSpan::NONE, SrcSpan::NONE),
        Some((start, end)) => signature_span(start, end, params),
    };
    let brace = brace.trim_start();
    let block = crate::parser::stmt::control::parsed_block::block_spans(brace, brace, rest, body);
    Some(Box::new(RoutineSpans {
        name,
        signature,
        returns,
        block,
        traits,
        only: false,
        name_written: None,
        site: crate::ast::parsed::RoutineSite(crate::parser::primary::routine_site(name)),
        outer_args: Default::default(),
    }))
}

/// A signature runs from its first parameter (or its `-->` when it has none)
/// to the end of its last, or of its return part; an empty one sits where its
/// parameters would start. The second range is the return part's (`Int` of
/// `--> Int`), `SrcSpan::NONE` without one.
// Cost: O(p + n), p = parameters, n = length of the signature.
fn signature_span(start: &str, end: &str, params: &[ParamDef]) -> (SrcSpan, SrcSpan) {
    let written: Vec<SrcSpan> = params
        .iter()
        .map(|p| p.spans.param)
        .filter(|s| s.is_some())
        .collect();
    let returns = return_part(start, end);
    let span = match (written.first(), written.last(), returns) {
        (Some(first), _, Some((_, ret))) => SrcSpan::new(first.from as usize, ret.to as usize),
        (None, _, Some((arrow, ret))) => SrcSpan::new(arrow.from as usize, ret.to as usize),
        (Some(first), Some(last), None) => SrcSpan::new(
            first.from as usize,
            invocant_marker_end(start, end, params).unwrap_or(last.to as usize),
        ),
        _ => crate::parser::primary::source_span(start, start),
    };
    (span, returns.map_or(SrcSpan::NONE, |(_, ret)| ret))
}

/// `method m(A:D:)`: a signature whose last parameter is the invocant ends
/// after the `:` that marks it, as in Rakudo.
// Cost: O(n), n = length of the signature.
fn invocant_marker_end(start: &str, end: &str, params: &[ParamDef]) -> Option<usize> {
    if !params.last()?.is_invocant {
        return None;
    }
    let text = start.get(..start.len().checked_sub(end.len())?)?.trim_end();
    let colon = text.strip_suffix(':')?;
    let span = crate::parser::primary::source_span(&start[colon.len()..], &start[text.len()..]);
    span.is_some().then_some(span.to as usize)
}

/// Where the `-->` of a signature written from `start` to `end` is, and the
/// return part after it (blanks around it excluded).
// Cost: O(n), n = length of the signature.
fn return_part(start: &str, end: &str) -> Option<(SrcSpan, SrcSpan)> {
    let text = start.get(..start.len().checked_sub(end.len())?)?;
    let arrow = text.rfind("-->")?;
    let after = &text[arrow + 3..];
    let ret = after.trim_start();
    let ret_text = ret.trim_end();
    if ret_text.is_empty() {
        return None;
    }
    let ret_end = &ret[ret_text.len()..];
    let arrow_text = &text[arrow..];
    let arrow_span = crate::parser::primary::source_span(arrow_text, &arrow_text[3..]);
    let ret_span = crate::parser::primary::source_span(ret, ret_end);
    (arrow_span.is_some() && ret_span.is_some()).then_some((arrow_span, ret_span))
}

/// The positions of a package declaration whose name is at `name` and whose
/// `{` is at `brace`, its source ending at `rest`.
// Cost: O(s), s = statements of `body`.
pub fn package_spans(
    name: SrcSpan,
    brace: &str,
    rest: &str,
    body: &[Stmt],
) -> Option<Box<PackageSpans>> {
    let brace = brace.trim_start();
    let block = crate::parser::stmt::control::parsed_block::block_spans(brace, brace, rest, body);
    Some(Box::new(PackageSpans { name, block }))
}

/// Mark a parsed routine declaration as written with the `only` declarator.
// Cost: O(1).
pub fn mark_only(stmt: &mut Stmt) {
    if let Stmt::SubDecl { spans, .. } | Stmt::MethodDecl { spans, .. } = stmt
        && let Some(spans) = spans
    {
        spans.only = true;
    }
}

/// Remember how a routine's name was written when the canonical name spells
/// it differently: an operator's symbol (`«<< >>»` vs `<<< >>>`), or a
/// colonpair's value (`a:x(3)` vs `a:x<3>`).
// Cost: O(n), n = length of the written name.
pub fn note_written_name(stmt: &mut Stmt, written: &str) {
    if let Stmt::SubDecl { name, spans, .. } = stmt {
        note_written_spans(spans, &name.resolve(), written);
    }
}

/// [`note_written_name`] on the spans themselves, for a declaration whose
/// statement is not built yet (a method).
// Cost: O(n), n = length of the written name.
pub fn note_written_spans(
    spans: &mut Option<Box<crate::ast::parsed::RoutineSpans>>,
    canonical: &str,
    written: &str,
) {
    if let Some(spans) = spans
        && let Some(written) = name_as_written(canonical, written)
    {
        spans.name_written = Some(written);
    }
}

/// `written`, when the routine name `canonical` does not keep how it spells a
/// colonpair (see [`note_written_name`]).
// Cost: O(n), n = length of the written name.
pub fn name_as_written(canonical: &str, written: &str) -> Option<Box<str>> {
    if written == canonical {
        return None;
    }
    let pairs = crate::parser::written_name_colonpairs(written)?;
    let respelled = pairs.starts_with(":<<")
        || pairs.starts_with(":\u{ab}")
        || pairs.starts_with(":[")
        // `method a:x(3) { }` is named `a:x<3>`.
        || pairs[1..].starts_with(char::is_alphabetic)
            && (pairs.contains(['(', '[', '\u{ab}']) || pairs.contains("<<"));
    respelled.then(|| written.into())
}
