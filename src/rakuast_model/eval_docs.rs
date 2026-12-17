//! The declarator docs of a RakuAST tree that `EVAL` runs.
//!
//! A parsed unit hands the runtime a table of documented declarations
//! (`parser::decl_doc`), keyed by the name `.WHY` and `$=pod` look them up by
//! (`&sub`, `Pkg::method`, `Pkg::$!attr`, `R/role.1`, `&m/multi.0`). A tree that
//! never went through the parser carries its docs in the hidden
//! `declarator-docs-*` fields of the declaration nodes, so this builds the
//! same table from them, with the parser's keys: candidate and role-variant
//! indices count every declaration, documented or not, in source order.

use crate::rakuast::{
    RakuAstClass as C, RakuAstField, RakuAstFieldValue, RakuAstNode, declarator_docs,
    is_unvisited_field, resolve,
};
use crate::decl_doc::{DocComment, DocDeclKind};
use crate::rakuast::Item;
use crate::rakuast::ItemView;
use std::collections::HashMap;

#[derive(Default)]
struct Collector {
    packages: Vec<String>,
    multi_counters: HashMap<String, usize>,
    role_counters: HashMap<String, usize>,
    /// The base keys of the routines being visited, innermost last: a
    /// parameter's doc is filed under its routine's (`&f::$a`).
    routines: Vec<String>,
    out: Vec<DocComment>,
}

fn str_field(node: &RakuAstNode, name: &str) -> Option<String> {
    node.fields.iter().find_map(|f| match (&f.name, &f.value) {
        (Some(n), RakuAstFieldValue::Node(v)) if *n == name => match v.view() {
            ItemView::Str(s) => Some(s.to_string()),
            _ => None,
        },
        _ => None,
    })
}

fn is_package(class: C) -> bool {
    matches!(
        class,
        C::Class | C::Role | C::Grammar | C::Module | C::Package
    )
}

impl Collector {
    fn member_key(&self, name: &str) -> String {
        match self.packages.last() {
            Some(pkg) => crate::qualified::qualified_text(pkg.as_str(), name).to_string(),
            None => name.to_string(),
        }
    }

    /// The key a routine node files its parameters' docs under: `&name`,
    /// `Pkg::method`, or `&<anon>` for an anonymous sub.
    // Cost: O(f), f = fields of the node.
    fn routine_base(&self, node: &RakuAstNode) -> Option<String> {
        match (node.class, resolve::package_name(node)) {
            (C::Method | C::Submethod, Some(name)) => Some(self.member_key(&name)),
            (C::Sub, Some(name)) => Some(format!("&{name}")),
            (C::Sub, None) => Some("&<anon>".to_string()),
            _ => None,
        }
    }

    // Cost: O(size of the subtree).
    fn visit(&mut self, node: &RakuAstNode) {
        let doc = declarator_docs::doc(node);
        let mut entered_package = false;
        let routine = self.routine_base(node);
        match node.class {
            c if is_package(c) => {
                if let Some(name) = resolve::package_name(node) {
                    let full = match self.packages.last() {
                        Some(parent) if !crate::qualified::is_qualified_str(&name) => {
                            crate::qualified::qualified_text(parent.as_str(), name.as_str())
                                .to_string()
                        }
                        _ => name,
                    };
                    let mut key = full.clone();
                    if c == C::Role {
                        let counter = self.role_counters.entry(full.clone()).or_insert(0);
                        if *counter > 0 {
                            key = format!("{full}/role.{counter}");
                        }
                        *counter += 1;
                    }
                    if let Some(doc) = doc {
                        self.out.push(DocComment {
                            doc,
                            wherefore_name: full.clone(),
                            key,
                            kind: DocDeclKind::Package,
                            ..DocComment::default()
                        });
                    }
                    self.packages.push(full);
                    entered_package = true;
                }
            }
            // `my $f = anon Str sub {}; #= doc`: an anonymous routine is
            // listed in `$=pod` under the parser's `&<anon>` key (#16356).
            C::Sub if resolve::package_name(node).is_none() => {
                if let Some(doc) = doc {
                    self.out.push(DocComment {
                        doc,
                        wherefore_name: "&<anon>".to_string(),
                        key: "&<anon>".to_string(),
                        kind: DocDeclKind::Sub,
                        return_type: anon_return_type(node),
                        is_anonymous: true,
                        ..DocComment::default()
                    });
                }
            }
            C::Sub | C::Method | C::Submethod => {
                if let Some(name) = resolve::package_name(node) {
                    let callable = match node.class {
                        C::Method => Some("Method"),
                        C::Submethod => Some("Submethod"),
                        _ => None,
                    };
                    let base = match callable {
                        Some(_) => self.member_key(&name),
                        None => format!("&{name}"),
                    };
                    let multiness = str_field(node, "multiness");
                    let mut key = base.clone();
                    if multiness.as_deref() == Some("multi") {
                        let counter = self.multi_counters.entry(base.clone()).or_insert(0);
                        key = format!("{base}/multi.{counter}");
                        *counter += 1;
                    }
                    if let Some(doc) = doc {
                        self.out.push(DocComment {
                            doc,
                            wherefore_name: base,
                            key,
                            kind: DocDeclKind::Sub,
                            is_proto: multiness.as_deref() == Some("proto"),
                            callable_type_override: callable.map(str::to_string),
                            ..DocComment::default()
                        });
                    }
                }
            }
            C::TokenDeclaration | C::RuleDeclaration | C::RegexDeclaration => {
                if let (Some(name), Some(doc)) = (resolve::package_name(node), doc) {
                    let key = self.member_key(&name);
                    self.out.push(DocComment {
                        doc,
                        wherefore_name: key.clone(),
                        key,
                        kind: DocDeclKind::GrammarRule,
                        ..DocComment::default()
                    });
                }
            }
            // `#| doc enum E <a b>` / `subset S of Int`: filed under the bare
            // name, as the parser files a non-container package (#16356).
            C::TypeEnum | C::TypeSubset => {
                if let (Some(name), Some(doc)) = (resolve::package_name(node), doc) {
                    self.out.push(DocComment {
                        doc,
                        wherefore_name: name.clone(),
                        key: name,
                        kind: DocDeclKind::Package,
                        ..DocComment::default()
                    });
                }
            }
            // `sub f($a, #= doc`: filed under the routine's key (`&f::$a`).
            C::Parameter => {
                let sigiled = crate::rakuast::infix_origins::child(node, "target")
                    .filter(|t| t.class == C::ParameterTargetVar)
                    .and_then(|t| str_field(t, "name"));
                if let (Some(sigiled), Some(doc)) = (sigiled, doc) {
                    let key = match self.routines.last() {
                        Some(owner) => {
                            crate::qualified::qualified_text(owner.as_str(), sigiled.as_str())
                                .to_string()
                        }
                        None => sigiled.clone(),
                    };
                    self.out.push(DocComment {
                        doc,
                        wherefore_name: sigiled,
                        key,
                        kind: DocDeclKind::Param,
                        ..DocComment::default()
                    });
                }
            }
            C::VarDeclarationSimple if str_field(node, "scope").as_deref() == Some("has") => {
                if let (Some(name), Some(doc)) = (
                    resolve::package_name(node).or_else(|| {
                        // `desigilname` is the attribute's name.
                        attribute_name(node)
                    }),
                    doc,
                ) {
                    let sigil = str_field(node, "sigil").unwrap_or_default();
                    let key = self.member_key(&format!("{sigil}!{name}"));
                    self.out.push(DocComment {
                        doc,
                        wherefore_name: key.clone(),
                        key,
                        kind: DocDeclKind::Attr,
                        ..DocComment::default()
                    });
                }
            }
            _ => {}
        }
        let entered_routine = routine.is_some();
        if let Some(routine) = routine {
            self.routines.push(routine);
        }
        for field in &node.fields {
            self.visit_field(node, field);
        }
        if entered_routine {
            self.routines.pop();
        }
        if entered_package {
            self.packages.pop();
        }
    }

    fn visit_field(&mut self, node: &RakuAstNode, field: &RakuAstField) {
        if is_unvisited_field(node, field) || declarator_docs::is_field(field) {
            return;
        }
        let values: Vec<&Item> = match &field.value {
            RakuAstFieldValue::Node(v) => vec![v],
            RakuAstFieldValue::List(items) => items.iter().collect(),
            RakuAstFieldValue::Adverb(_) => Vec::new(),
        };
        for value in values {
            if let ItemView::RakuAst(child) = value.view() {
                self.visit(child);
            }
        }
    }
}

/// The return type an anonymous routine's signature names (`anon Str sub`).
// Cost: O(f), f = fields of the node and its signature.
fn anon_return_type(node: &RakuAstNode) -> Option<String> {
    let signature = crate::rakuast::infix_origins::child(node, "signature")?;
    let returns = crate::rakuast::infix_origins::child(signature, "returns")?;
    resolve::type_node_name(returns)
}

/// The attribute name of a `has` declaration (`has $.a` is `a`).
fn attribute_name(node: &RakuAstNode) -> Option<String> {
    let field = node.fields.iter().find(|f| f.name == Some("desigilname"))?;
    let RakuAstFieldValue::Node(name) = &field.value else {
        return None;
    };
    let ItemView::RakuAst(name) = name.view() else {
        return None;
    };
    match crate::rakuast::name_parts::name_shape(name) {
        Some(crate::rakuast::name_parts::NameShape::Identifier(name)) => Some(name),
        _ => None,
    }
}

/// The table of documented declarations of the tree rooted at `root`, in
/// source order.
// Cost: O(n), n = nodes of the tree.
pub(crate) fn collect(root: &RakuAstNode) -> Vec<DocComment> {
    let mut collector = Collector::default();
    if root.class != C::StatementList {
        collector.visit(root);
        return collector.out;
    }
    // The unit's Pod text is its top-level `Doc::Block` statements written in
    // order (`doc_source::pod_source`); a declaration is placed at the length
    // of the text before it, so `$=pod` interleaves them as the tree does.
    let mut pod_len = 0usize;
    // A parsed tree's Pod is read from the source it came from, whose blocks
    // sit at the source's own byte offsets: a declaration is placed at its
    // statement's byte offset there, not after the written-back text.
    let source = crate::rakuast::origin_pod_source(root);
    for field in &root.fields {
        let RakuAstFieldValue::Node(value) = &field.value else {
            collector.visit_field(root, field);
            continue;
        };
        let ItemView::RakuAst(child) = value.view() else {
            continue;
        };
        if child.class == C::DocBlock {
            pod_len += crate::rakuast::doc_source::block_source(child).map_or(0, |text| text.len());
            continue;
        }
        let before = collector.out.len();
        collector.visit(child);
        let start = source
            .as_deref()
            .and_then(|text| crate::rakuast::doc_source::byte_offset_of_origin(child, text))
            .unwrap_or(pod_len);
        for doc in &mut collector.out[before..] {
            doc.start = start;
        }
    }
    collector.out
}
