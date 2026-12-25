//! Which declarator comment documents a lexical type (`my class`, `my role`,
//! `my enum`, ...).
//!
//! The parser files a comment under the name the type was declared with, which
//! same-named types of sibling blocks share. A lexical type is told apart by
//! the id of its declaration (`Name\0<decl_id>`), so the unit's declarations
//! are counted here the way the parser counted them (`DocComment::nth`).

use super::*;
use crate::ast::Stmt;
use crate::compiler::Compiler;
use crate::runtime::declarator_docs::{DeclaratorDocs, LineDoc};
use rustc_hash::FxHashMap;

/// A lexical type, as the parser's comments name it.
#[derive(Clone)]
struct LexicalType {
    /// The name its comments are filed under.
    key: Symbol,
    /// Which declarations of that name it is, counted over the unit: one, or
    /// one per candidate of a role group.
    nths: Vec<usize>,
    /// The stubs declared for it, counted likewise. A stub without a
    /// declaration is in `nths`.
    stubs: Vec<usize>,
}

/// The lexical types of a unit, by the id of their declaration.
#[derive(Clone, Default)]
pub(crate) struct LexicalTypes(FxHashMap<u64, LexicalType>);

/// The id in the storage name of a lexical type (`Name\0<decl_id>`).
// Cost: O(n), n = length of `name`.
fn site_of(name: &str) -> Option<u64> {
    name.rsplit_once('\u{0}')?.1.parse().ok()
}

/// The name, declaration id and body of a type declaration; the id only when
/// it is lexical.
// Cost: O(1).
fn declared_type(stmt: &Stmt) -> Option<(Symbol, Option<u64>, &[Stmt])> {
    let (name, lexical, decl_id, body): (_, _, _, &[Stmt]) = match stmt {
        Stmt::ClassDecl { name, is_lexical, decl_id, body, .. }
        | Stmt::RoleDecl { name, is_lexical, decl_id, body, .. } => {
            (*name, *is_lexical, *decl_id, body)
        }
        Stmt::Package { name, is_my, decl_id, body, .. } => (*name, *is_my, *decl_id, body),
        Stmt::EnumDecl { name, is_my, decl_id, .. }
        | Stmt::SubsetDecl { name, is_my, decl_id, .. } => (*name, *is_my, *decl_id, &[]),
        _ => return None,
    };
    Some((name, (lexical && decl_id != 0).then_some(decl_id), body))
}

/// Counts the type declarations of a unit while its statements are walked.
#[derive(Default)]
pub(super) struct TypeCounter {
    counters: FxHashMap<Symbol, usize>,
    types: LexicalTypes,
}

impl TypeCounter {
    /// Count `stmt`, whose comments are filed under `key`, and answer which
    /// declaration of that name it is.
    // Cost: O(1).
    pub(super) fn count(&mut self, stmt: &Stmt, key: &str) -> usize {
        let key = Symbol::intern(key);
        let counter = self.counters.entry(key).or_insert(0);
        let nth = *counter;
        *counter += 1;
        if let Some((_, Some(site), _)) = declared_type(stmt) {
            self.types.0.insert(site, LexicalType { key, nths: vec![nth], stubs: Vec::new() });
        }
        nth
    }

    /// Join the declarations of `stmts` that make one type: the candidates of
    /// a role, and a stub with the declaration that completes it. Called when
    /// the statements have been counted.
    // Cost: O(s + b), s = statements, b = the statements of their type bodies.
    pub(super) fn join_same_scope(&mut self, stmts: &[Stmt]) {
        let mut scope: FxHashMap<Symbol, Vec<(u64, bool)>> = FxHashMap::default();
        for stmt in stmts {
            if let Some((name, Some(site), body)) = declared_type(stmt) {
                let stub = Compiler::is_stub_class_body(body);
                scope.entry(name).or_default().push((site, stub));
            }
        }
        for sites in scope.into_values().filter(|sites| sites.len() > 1) {
            let nths_of = |stubs: bool| -> Vec<usize> {
                sites
                    .iter()
                    .filter(|(_, stub)| stubs == *stub)
                    .filter_map(|(site, _)| self.types.0.get(site))
                    .flat_map(|known| known.nths.iter().copied())
                    .collect()
            };
            let mut nths = nths_of(false);
            let mut stubs = nths_of(true);
            if nths.is_empty() {
                std::mem::swap(&mut nths, &mut stubs);
            }
            for (site, _) in &sites {
                if let Some(known) = self.types.0.get_mut(site) {
                    known.nths.clone_from(&nths);
                    known.stubs.clone_from(&stubs);
                }
            }
        }
    }

    pub(super) fn finish(self) -> LexicalTypes {
        self.types
    }
}

impl Interpreter {
    /// What the unit's comments say about `target`, when it is a lexical type
    /// of the unit, a candidate of a lexical role, or an attribute of either.
    // Cost: O(n + c), n = length of the type's name, c = comments of the unit.
    pub(super) fn lexical_type_doc(&self, target: &Value) -> LineDoc {
        if self.declarator_docs.lexical_types.0.is_empty() {
            return LineDoc::Unknown;
        }
        let text = |key: &str| match target.view() {
            ValueView::Instance { attributes, .. } => attributes
                .as_map()
                .get(key)
                .map(Value::to_string_value),
            _ => None,
        };
        match target.view() {
            ValueView::Package(name) => self.type_doc(name.as_str(), 0),
            ValueView::Instance { class_name, .. }
                if crate::value::attribute_class::is_attribute_class(class_name) =>
            {
                let (Some(owner), Some(name)) = (text("__mutsu_attr_owner"), text("name")) else {
                    return LineDoc::Unknown;
                };
                let Some(known) = self.lexical_type(&owner) else {
                    return LineDoc::Unknown;
                };
                let member = crate::qualified::qualified(known.key, Symbol::intern(&name));
                self.declarator_docs
                    .nth_doc(DocDeclKind::Attr, member.as_str(), &known.nths)
            }
            ValueView::Instance { .. } => {
                let (Some(index), Some(base)) = (
                    declarator_docs::line_attribute(target, "__mutsu_role_candidate_idx"),
                    text("__mutsu_role_base_name"),
                ) else {
                    return LineDoc::Unknown;
                };
                self.type_doc(&base, index)
            }
            _ => LineDoc::Unknown,
        }
    }

    // Cost: O(n + c), as `lexical_type_doc`.
    fn type_doc(&self, name: &str, candidate: usize) -> LineDoc {
        let Some(known) = self.lexical_type(name) else {
            return LineDoc::Unknown;
        };
        let doc_of = |nths: &[usize]| {
            self.declarator_docs
                .nth_doc(DocDeclKind::Package, known.key.as_str(), nths)
        };
        match known.nths.get(candidate) {
            Some(nth) => match doc_of(std::slice::from_ref(nth)) {
                LineDoc::Undocumented if candidate == 0 => doc_of(&known.stubs),
                doc => doc,
            },
            None => LineDoc::Unknown,
        }
    }

    /// The lexical type of the unit registered under `name`.
    // Cost: O(n), n = length of `name`.
    fn lexical_type(&self, name: &str) -> Option<&LexicalType> {
        // The first `my enum` of a name is stored under the name itself.
        let site =
            site_of(name).or_else(|| self.types.registry().enum_sites.get(name).copied())?;
        self.declarator_docs.lexical_types.0.get(&site)
    }
}

impl DeclaratorDocs {
    /// The comment of one of the declarations `nths` among those of `name`.
    // Cost: O(c), c = comments of the unit.
    fn nth_doc(&self, kind: DocDeclKind, name: &str, nths: &[usize]) -> LineDoc {
        for (at, comment) in self.doc_comment_list.iter().enumerate() {
            if comment.kind != kind || comment.wherefore_name != name {
                continue;
            }
            match comment.nth {
                Some(nth) if nths.contains(&nth) => return LineDoc::Documented(at),
                Some(_) => {}
                None => return LineDoc::Unknown,
            }
        }
        LineDoc::Undocumented
    }
}
