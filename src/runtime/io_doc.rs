use super::*;
use crate::value::ValueMap;

/// The `Parameter` a comment documents, from the declaration the parser kept.
// Cost: O(n), n = size of the declaration.
fn declared_param(dc: &DocComment) -> Option<Value> {
    use crate::value::signature::{SigHome, make_parameter_value_for_owner, param_def_to_sig_param};
    let param = dc.param.as_deref()?;
    let home = if param.in_block { SigHome::Block } else { SigHome::Routine };
    let owner = dc.key.strip_suffix(dc.wherefore_name.as_str())?;
    Some(make_parameter_value_for_owner(
        &param_def_to_sig_param(&param.def, home),
        owner.strip_suffix("::").unwrap_or(owner),
        None,
    ))
}

impl Interpreter {

    /// Add Pod::Block::Declarator entries to $=pod from doc_comment_list.
    pub(super) fn add_declarator_pod_entries(&mut self, declarants: &ValueMap) {
        use super::DocDeclKind;
        // Get existing $=pod entries
        let mut pod_entries: Vec<Value> =
            if let Some(ValueView::Array(arr, _)) = self.env.get("=pod").map(Value::view) {
                arr.iter().cloned().collect()
            } else {
                Vec::new()
            };
        // Add declarator doc entries, preferring the concrete declarant built
        // from the AST: DOC INIT runs before the program's registration
        // opcodes, but Pod::To::Text needs both `.WHY` identity and the
        // routine's real signature at that point.
        let mut declarator_entries: Vec<(usize, Value)> = Vec::new();
        for (at, dc) in self.declarator_docs.doc_comment_list.iter().enumerate() {
            // The key first: it is what distinguishes the candidates of a
            // multi (`&mm/multi.0` vs `&mm/multi.1`) and one routine's `$a`
            // from another's. `wherefore_name` is the fallback for a
            // declaration whose key is simply its name.
            let wherefore = declared_param(dc).or_else(|| {
                if dc.is_anonymous {
                    return None;
                }
                    dc.nth
                        .and_then(|nth| {
                            declarants.get(&super::run_pod_declarants::nth_key(
                                &dc.wherefore_name,
                                nth,
                            ))
                        })
                        .or_else(|| declarants.get(&dc.key))
                        .or_else(|| declarants.get(&dc.wherefore_name))
                        .cloned()
                })
                .unwrap_or_else(|| match dc.kind {
                    DocDeclKind::Package => {
                        Value::package(crate::symbol::Symbol::intern(&dc.wherefore_name))
                    }
                    DocDeclKind::Block => Value::package(crate::sym!("Block")),
                    DocDeclKind::Sub => {
                        // Use callable_type_override if set (Method, Submethod).
                        // A proto handle's .^name is "Sub" too (Rakudo; "Routine"
                        // is never a concrete value's type), so no proto case.
                        let base_type = if let Some(ref ct) = dc.callable_type_override {
                            ct.as_str()
                        } else {
                            "Sub"
                        };
                        // For subs with return types (e.g., "anon Str sub {}"),
                        // produce "Sub+{Callable[Str]}" format. Only a Sub:
                        // rakudo leaves a Method/Submethod's name alone.
                        let type_name = match dc.return_type {
                            Some(ref rt) if base_type == "Sub" => {
                                format!("{}+{{Callable[{}]}}", base_type, rt)
                            }
                            _ => base_type.to_string(),
                        };
                        Value::package(crate::symbol::Symbol::intern(&type_name))
                    }
                    DocDeclKind::GrammarRule => {
                        Value::package(crate::sym!("Regex"))
                    }
                    DocDeclKind::Attr => Value::package(crate::sym!("Attribute")),
                    DocDeclKind::Param => {
                        Value::package(crate::sym!("Parameter"))
                    }
                    // Left out of the installed table (see `install_doc_comments`).
                    DocDeclKind::Variable => Value::NIL,
                });
            let object_id = match wherefore.view() {
                ValueView::Sub(data) => Some(data.id),
                ValueView::WeakSub(data) => data.upgrade().map(|data| data.id),
                ValueView::Instance { id, .. } => Some(id),
                _ => None,
            };
            let pod_entry = crate::runtime::methods_introspect::make_pod_declarator(&dc.doc, wherefore);
            if let Some(object_id) = object_id {
                self.declarator_docs
                    .why_object_cache
                    .insert(object_id, pod_entry.clone());
            }
            // `.WHY` answers this very block.
            self.declarator_docs
                .why_cache
                .insert(super::declarator_docs::listed_key(at), pod_entry.clone());
            if !dc.is_anonymous {
                self.declarator_docs
                    .why_cache
                    .insert(dc.key.clone(), pod_entry.clone());
            }
            declarator_entries.push((dc.start, pod_entry));
        }
        // Source order: the Pod blocks and the declarator blocks interleave as
        // they are written. Without block offsets (a tree, a precompiled
        // module) the declarators follow the blocks.
        let starts = std::mem::take(&mut self.declarator_docs.pod_block_starts);
        if starts.len() == pod_entries.len() {
            // Equal offsets (a tree's text offsets) mean the declarator comes
            // first: one after a block starts past that block's start.
            let mut merged: Vec<(usize, u8, Value)> = starts
                .into_iter()
                .zip(pod_entries)
                .map(|(start, entry)| (start, 1, entry))
                .collect();
            merged.extend(declarator_entries.into_iter().map(|(start, entry)| (start, 0, entry)));
            merged.sort_by_key(|(start, kind, _)| (*start, *kind));
            pod_entries = merged.into_iter().map(|(_, _, v)| v).collect();
        } else {
            pod_entries.extend(declarator_entries.into_iter().map(|(_, v)| v));
        }
        self.env
            .insert("=pod".to_string(), Value::real_array(pod_entries));
    }
}

impl crate::runtime::declarator_docs::DeclaratorDocs {
    /// Install the declarator documentation the parser attached to this
    /// compilation unit's declarations (ADR-0136): `doc_comment_list` in
    /// source order for `$=pod`, and `doc_comments` keyed the way `.WHY`
    /// looks a named declaration up. An anonymous routine or block has no
    /// name to be found by -- its code object carries its documentation (see
    /// `crate::decl_doc::DeclDoc`) -- so it is listed for `$=pod` only.
    pub(super) fn install_doc_comments(&mut self, docs: Vec<DocComment>) {
        self.why_cache.clear();
        self.why_object_cache.clear();
        // A variable's documentation is read by the RakuAST model only.
        let docs: Vec<DocComment> = docs
            .into_iter()
            .filter(|dc| dc.kind != DocDeclKind::Variable)
            .collect();
        self.doc_comments = std::sync::Arc::new(
            docs.iter()
                .filter(|dc| !dc.is_anonymous)
                .map(|dc| (dc.key.clone(), dc.clone()))
                .collect(),
        );
        self.doc_comment_list = std::sync::Arc::new(docs);
    }
}
