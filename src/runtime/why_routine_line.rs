//! `.WHY` of a named routine by its declaration line (#21908).
//!
//! A named routine's declarator comment is filed under its name (`&ss`,
//! `&mm/multi.0`), which two lexical routines of the same name in sibling
//! blocks share. Each comment also records the line its declaration starts
//! on, and a routine knows the line it was declared on, so the pair picks the
//! routine's own comment.

use super::*;

impl Interpreter {
    /// The key of the running unit's declarator comment that documents the
    /// named routine `sub_data`: a routine comment of the same name whose
    /// declaration starts on the routine's own line. `None` for an anonymous
    /// routine, one with no recorded line, or when no comment matches (the
    /// name-keyed lookup then applies).
    ///
    /// `Some(None)` when the routine is not documented although same-named
    /// ones are: every comment of the name records its line and none is the
    /// routine's, so the name-keyed lookup would hand it a sibling's comment.
    // Cost: O(d), d = the unit's declarator comments.
    pub(super) fn routine_doc_key_by_line(
        &self,
        sub_data: &crate::value::SubData,
    ) -> Option<Option<String>> {
        if sub_data.name.is_empty() {
            return None;
        }
        let line = u32::try_from(sub_data.source_line?).ok()?;
        if line == 0 {
            return None;
        }
        let name = sub_data.name.resolve();
        let mut named = self.declarator_docs.doc_comments.values().filter(|dc| {
            dc.kind == DocDeclKind::Sub
                && !dc.is_anonymous
                && dc.wherefore_name.strip_prefix('&') == Some(name.as_str())
        });
        let mut all_lined = true;
        let mut any = false;
        for dc in named.by_ref() {
            any = true;
            if dc.line == line {
                return Some(Some(dc.key.clone()));
            }
            all_lined &= dc.line != 0;
        }
        (any && all_lined).then_some(None)
    }
}
