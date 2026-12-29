//! `R[Int]`, `K()` and `O::c(1)` on a type or a constant of the scope `Str.AST`
//! is called in (#24929). The conversion knows no such name and reads an
//! element access or a routine call; rakudo's parse (2026.12) has
//!
//! - `R[Int]` of a role `R`: `Type::Parameterized(R, ArgList(Int))`;
//! - `K()` and `K(Int)` of a type `K`: `Type::Coercion(K, Int)`;
//! - `K(1)` of a type and `O::c()` of a constant:
//!   `ApplyPostfix(K, Call::Term(ArgList(1)))`.

use super::super::view::node_field;
use super::super::{RakuAstClass as C, RakuAstField, RakuAstFieldValue, RakuAstNode, type_call};
use super::{Scopes, held_node, installed, type_node_name};
use crate::rakuast::bareword::simple_type_node;
use crate::rakuast::declared_routines::is_source_bareword;
use crate::rakuast::{Item, ItemView};

/// Give `node` the shape rakudo's parse has for a call or a subscript on a
/// name of the calling scope.
// Cost: O(d + k + a), d = scope depth, k = length of the name, a = arguments,
// plus the probes of the calling scope.
pub(super) fn reshape(node: &mut RakuAstNode, scopes: &Scopes) {
    if !scopes.keep_shape {
        return;
    }
    let shaped = match node.class {
        C::ApplyPostfix => parameterized(node, scopes),
        C::CallName if !is_source_bareword(node) => called(node, scopes),
        _ => None,
    };
    if let Some(mut shaped) = shaped {
        shaped.origin = node.origin.clone();
        *node = shaped;
    }
}

/// Whether `name` is one only the calling scope knows.
// Cost: O(d + k), d = scope depth, k = length of the name.
fn is_outer(name: &str, scopes: &Scopes) -> bool {
    scopes.find(name).is_none()
        && installed::find(name, scopes).is_none()
        && !crate::core_type_names::contains(name)
        && !(scopes.declared_routine)(name)
}

/// The type `R[…]`, or the coercion type `R[…]()`, of a role of the calling
/// scope.
// Cost: as [`reshape`].
fn parameterized(node: &RakuAstNode, scopes: &Scopes) -> Option<RakuAstNode> {
    if node.origin.3.as_deref() == Some(super::super::subscript_node::DOTTED_INDEX) {
        return None;
    }
    let operand = held_node(node, "operand")?;
    let postfix = held_node(node, "postfix")?;
    if postfix.class == C::CallTerm {
        if operand.class != C::ApplyPostfix || held_node(postfix, "args").is_some() {
            return None;
        }
        let base = parameterized(operand, scopes).filter(|base| base.class != C::TypeCoercion)?;
        return Some(made(
            C::TypeCoercion,
            vec![node_field(Some("base-type"), base)],
        ));
    }
    let is_name = matches!(operand.class, C::TermName | C::TypeSimple)
        || operand.class == C::CallName && is_source_bareword(operand);
    if postfix.class != C::PostcircumfixArrayIndex || !is_name {
        return None;
    }
    let name = type_node_name(operand)?;
    if !is_outer(&name, scopes) || !(scopes.parameterize_role)(&name) || postfix.fields.len() != 1 {
        return None;
    }
    let mut base = simple_type_node(&name);
    base.origin = operand.origin.clone();
    let mut fields = vec![node_field(Some("base-type"), base)];
    let args = subscript_items(held_node(postfix, "index")?)?;
    if !args.is_empty() {
        let args = args.into_iter().map(|item| RakuAstField {
            name: None,
            value: RakuAstFieldValue::Node(item),
        });
        fields.push(node_field(Some("args"), made(C::ArgList, args.collect())));
    }
    Some(made(C::TypeParameterized, fields))
}

/// The items written in the subscript `index`; `None` for more than one
/// statement or one that is no plain expression.
// Cost: O(a), a = items.
fn subscript_items(index: &RakuAstNode) -> Option<Vec<Item>> {
    let statements = items(index);
    let [statement] = &statements[..] else {
        return statements.is_empty().then(Vec::new);
    };
    let ItemView::RakuAst(statement) = statement.view() else {
        return None;
    };
    if statement.class != C::StatementExpression || statement.fields.len() != 1 {
        return None;
    }
    let RakuAstFieldValue::Node(expression) = &statement.fields.first()?.value else {
        return None;
    };
    if let ItemView::RakuAst(list) = expression.view()
        && list.class == C::ApplyListInfix
        && let Some(infix) = held_node(list, "infix")
        && super::leaf(infix, "operator").as_deref() == Some(",")
    {
        let operands = list.fields.iter().find(|f| f.name == Some("operands"))?;
        if let RakuAstFieldValue::List(operands) = &operands.value {
            return Some(operands.clone());
        }
    }
    Some(vec![expression.clone()])
}

/// The children `node` holds without a name.
// Cost: O(c), c = children.
fn items(node: &RakuAstNode) -> Vec<Item> {
    let mut found = Vec::new();
    for field in &node.fields {
        match &field.value {
            RakuAstFieldValue::Node(item) => found.push(item.clone()),
            RakuAstFieldValue::List(items) => found.extend(items.iter().cloned()),
            RakuAstFieldValue::Adverb(_) => {}
        }
    }
    found
}

/// The call `K(…)` of a type, or `O::c(…)` of a constant, of the calling scope.
// Cost: as [`reshape`].
fn called(node: &RakuAstNode, scopes: &Scopes) -> Option<RakuAstNode> {
    let name = type_node_name(node)?;
    if !is_outer(&name, scopes) {
        return None;
    }
    let is_type = (scopes.imported_type)(&name);
    let is_qualified = crate::qualified::is_qualified_str(&name);
    if !is_type && !(is_qualified && (scopes.outer_term)(&name)) {
        return None;
    }
    let args = held_node(node, "args");
    let written = args.map(items).unwrap_or_default();
    if is_type {
        let constraint = match &written[..] {
            [] => Some(None),
            [only] => type_word(only, scopes).map(Some),
            _ => None,
        };
        if let Some(constraint) = constraint {
            let mut fields = vec![node_field(Some("base-type"), simple_type_node(&name))];
            fields.extend(constraint.map(|ty| node_field(Some("constraint"), ty)));
            return Some(made(C::TypeCoercion, fields));
        }
    }
    let mut operand = simple_type_node(&name);
    if !(is_type && is_qualified) {
        operand.class = C::TermName;
    }
    let mut call = Vec::new();
    if let Some(args) = args.filter(|_| !written.is_empty()) {
        call.push(node_field(Some("args"), RakuAstNode::clone(args)));
    }
    if is_type {
        call.push(type_call::marker());
    }
    Some(made(
        C::ApplyPostfix,
        vec![
            node_field(Some("operand"), operand),
            node_field(Some("postfix"), made(C::CallTerm, call)),
        ],
    ))
}

/// The type a sole argument names: a type node, or a bare name of a type of the
/// calling scope.
// Cost: O(k), k = length of the name, plus the type probe.
fn type_word(item: &Item, scopes: &Scopes) -> Option<RakuAstNode> {
    let ItemView::RakuAst(node) = item.view() else {
        return None;
    };
    match node.class {
        C::TypeSimple => Some(RakuAstNode::clone(node)),
        C::TermName | C::CallName if node.class == C::TermName || is_source_bareword(node) => {
            let name = type_node_name(node)?;
            (scopes.imported_type)(&name).then(|| simple_type_node(&name))
        }
        _ => None,
    }
}

// Cost: O(1).
fn made(class: C, fields: Vec<RakuAstField>) -> RakuAstNode {
    RakuAstNode {
        origin: Default::default(),
        class,
        fields,
    }
}
