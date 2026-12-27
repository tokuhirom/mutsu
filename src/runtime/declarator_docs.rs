//! Declarator docs of the running compilation unit (ADR-0136) and the
//! `.WHY` caches built over them. ADR-10779 first listed these under `io`;
//! they are per-compilation-unit declaration metadata, saved and restored
//! around a module load, so they form their own holder in the `module`
//! subsystem. A spawned thread starts with none.

use super::*;

#[derive(Default, Clone)]
pub(crate) struct DeclaratorDocs {
    /// Declarator docs keyed the way `.WHY` looks them up (see
    /// `install_doc_comments`).
    /// Shared: a string `EVAL` saves the table it replaces and puts it back,
    /// which costs an `Arc` copy, not the table's (#22586).
    pub(crate) doc_comments: std::sync::Arc<HashMap<String, DocComment>>,
    /// Ordered list of doc comments for $=pod
    pub(crate) doc_comment_list: std::sync::Arc<Vec<DocComment>>,
    /// Cache for .WHY results so identity checks (=:=) work
    pub(crate) why_cache: ValueMap,
    /// Pod declarators keyed by the concrete WHEREFORE object's stable id.
    /// DOC INIT uses AST-built declarants before runtime registration, so a
    /// name key would collide for multis and same-named parameters.
    pub(crate) why_object_cache: HashMap<u64, Value>,
    /// The source byte offset each Pod block of `$=pod` starts at, parallel to
    /// the entries `collect_pod_blocks` put there (empty when unknown); the
    /// declarator blocks are merged among them in source order.
    pub(crate) pod_block_starts: Vec<usize>,
    /// The named-declaration docs of every module loaded so far, by the
    /// module's compilation unit, in load order. A module's own
    /// [`Self::doc_comments`] are replaced by the importer's when the load
    /// ends, but a declaration of the module is documented for as long as it
    /// lives: `.WHY` on `&inc` finds `inc`'s doc after `use M` returned, from
    /// the importer and from the module's own routines alike (#12037). Only
    /// modules with at least one documented named declaration have an entry.
    pub(crate) loaded_units: Vec<(Symbol, std::sync::Arc<HashMap<String, DocComment>>)>,
    /// The `my class`es, `my role`s, ... of the unit, when it has comments.
    pub(crate) lexical_types: super::lexical_type_docs::LexicalTypes,
}

/// What the comments of a unit say about the declaration of one name on one
/// line.
pub(crate) enum LineDoc {
    /// Exactly this comment documents it: its place in `doc_comment_list`.
    Documented(usize),
    /// Declarations of that name are documented, this one is not.
    Undocumented,
    /// The line does not settle it: nothing of that name is documented, a
    /// line is unknown, or several declarations share the line.
    Unknown,
}

/// The parameter attribute that holds the line of the sub it belongs to.
const OWNER_LINE: &str = "__mutsu_owner_line";

/// Record on the parameters of `signature` the line their sub starts on.
// Cost: O(p), p = parameters, those of sub-signatures included.
pub(crate) fn note_owner_line(signature: &Value, line: u32) {
    let ValueView::Instance { attributes, .. } = signature.view() else {
        return;
    };
    let params = attributes.as_map().get("params").cloned();
    let Some(ValueView::Array(params, _)) = params.as_ref().map(Value::view) else {
        return;
    };
    for param in params.iter() {
        if let ValueView::Instance { attributes, .. } = param.view() {
            attributes.insert(OWNER_LINE, Value::int(i64::from(line)));
            // The parameters it unpacks its argument into are of the same sub.
            if let Some(unpacked) = attributes.as_map().get("sub_signature").cloned() {
                note_owner_line(&unpacked, line);
            }
        }
    }
}

/// The line [`note_owner_line`] recorded on a `Parameter`.
// Cost: O(1).
pub(crate) fn owner_line(param: &Value) -> Option<usize> {
    line_attribute(param, OWNER_LINE)
}

/// The line number the attribute `name` of an object holds.
// Cost: O(1).
pub(crate) fn line_attribute(object: &Value, name: &str) -> Option<usize> {
    let ValueView::Instance { attributes, .. } = object.view() else {
        return None;
    };
    match attributes.as_map().get(name)?.view() {
        ValueView::Int(line) => usize::try_from(line).ok(),
        _ => None,
    }
}

/// `key` with the storage names of lexical types (`A\0<decl_id>`) replaced by
/// the names they were declared with, which is what the parser files their
/// comments under; `None` when it holds none.
// Cost: O(|key|).
pub(crate) fn declared_key(key: &str) -> Option<String> {
    let (first, rest) = key.split_once('\u{0}')?;
    let mut declared = first.to_string();
    for part in rest.split('\u{0}') {
        declared.push_str(part.trim_start_matches(|c: char| c.is_ascii_digit()));
    }
    Some(declared)
}

/// The `why_cache` key of the comment at `at` in `doc_comment_list`.
// Cost: O(1).
pub(super) fn listed_key(at: usize) -> String {
    format!("\u{0}{at}")
}

/// `pod`, the declarator block of a declaration, with `declared` as what it
/// documents: Rakudo's `set_docee`, which `.WHY` calls.
// Cost: O(1).
pub(super) fn documenting(pod: Value, declared: &Value) -> Value {
    if let ValueView::Instance { attributes, .. } = pod.view() {
        attributes.insert("WHEREFORE", declared.clone());
    }
    pod
}

impl DeclaratorDocs {
    /// The comment of the declaration on `line` that `named` recognizes by
    /// kind and name.
    // Cost: O(c), c = declarator comments of the unit.
    pub(crate) fn doc_on_line(
        &self,
        line: usize,
        named: impl Fn(&DocComment) -> bool,
    ) -> LineDoc {
        let mut found = LineDoc::Unknown;
        for (at, comment) in self.doc_comment_list.iter().enumerate() {
            if comment.is_anonymous || !named(comment) {
                continue;
            }
            if comment.line == 0 {
                return LineDoc::Unknown;
            }
            if comment.line != line {
                if matches!(found, LineDoc::Unknown) {
                    found = LineDoc::Undocumented;
                }
            } else if matches!(found, LineDoc::Documented(_)) {
                return LineDoc::Unknown;
            } else {
                found = LineDoc::Documented(at);
            }
        }
        found
    }

    /// Keep what a module's load recorded once the load ends: its own named
    /// docs under `unit`, and the docs of the modules it loaded in turn (a
    /// nested load returned them to the table that was current while it ran,
    /// which is this one).
    // Cost: O(u + d), u = loaded units already recorded, d = the module's named docs.
    pub(crate) fn keep_loaded_unit(&mut self, unit: Symbol, module: DeclaratorDocs) {
        for (nested_unit, docs) in module.loaded_units {
            self.set_loaded_unit(nested_unit, docs);
        }
        if !module.doc_comments.is_empty() {
            self.set_loaded_unit(unit, module.doc_comments);
        }
    }

    fn set_loaded_unit(
        &mut self,
        unit: Symbol,
        docs: std::sync::Arc<HashMap<String, DocComment>>,
    ) {
        match self.loaded_units.iter_mut().find(|(u, _)| *u == unit) {
            Some(slot) => slot.1 = docs,
            None => self.loaded_units.push((unit, docs)),
        }
    }

    /// The doc a loaded module recorded under the first of `keys` it has an
    /// entry for. `unit` is the compilation unit the documented declaration
    /// was declared in, when the code object says (a routine does); with it
    /// only that unit's docs are consulted, so two modules documenting `&inc`
    /// stay apart. Without it (a type object names no file) every loaded unit
    /// is consulted in load order. Answers the unit too, to key the `.WHY`
    /// cache by.
    // Cost: O(u * k), u = loaded units consulted, k = keys.
    pub(crate) fn loaded_doc<'a>(
        &'a self,
        unit: Option<Symbol>,
        keys: &'a [String],
    ) -> Option<(Symbol, &'a String, &'a DocComment)> {
        self.loaded_units
            .iter()
            .filter(|(u, _)| unit.is_none_or(|wanted| wanted == *u))
            .find_map(|(u, docs)| {
                keys.iter()
                    .find_map(|key| docs.get(key).map(|doc| (*u, key, doc)))
            })
    }
}
