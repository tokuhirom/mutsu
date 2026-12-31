//! A declaration or variable assignment with a loose tail across the RakuAST boundary.
//!
//! `my $x = 1 and 2` and `my $x = 1, 2, 3` are one expression
//! in RakuAST, with the declaration as the leftmost operand of the whole thing:
//!
//! ```text
//! my $x = 1 and 2   ApplyInfix(left => VarDeclaration::Simple, infix => Infix("and"), right)
//! my $x = 1, 2, 3   ApplyListInfix(Infix(","), operands => (VarDeclaration::Simple, 2, 3))
//! ```
//!
//! The parser splits it into a head and a tail that re-reads the variable
//! ([`crate::ast::decl_tail`]), so the view puts the head back in place of
//! that re-read, and lowering takes it out again.

use super::lower::{lower_expr, lower_stmt, named_child, rakuast_node_of};
use super::view::{
    anonymous_declaration, expression_of, node_field, plain_infix, split_sigil, var_lexical,
    view_expr, view_stmt,
};
use super::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::ast::parse_failure::ParseFailure;
use crate::ast::{Expr, Stmt};
use crate::rakuast::{Item, ItemView};
use crate::scope::NameScope;

/// The operand an expression node starts with: the left of an infix, the first
/// operand of a list infix, and (with `postfix`) the operand of a postfix.
///
/// Lowering leaves a postfix out on purpose: rakudo drops the parentheses of a
/// postfix's operand, so `(my @a).push(1)` and `my @a.push(1)` are the same
/// node and cannot be told apart again. They compute the same thing, so the
/// view may build that node for either, and lowering reads it back the
/// parenthesized way.
// Cost: O(1).
fn leading_operand(node: &RakuAstNode, postfix: bool) -> Option<&RakuAstNode> {
    match node.class {
        RakuAstClass::ApplyInfix => named_child(node, "left").ok(),
        RakuAstClass::ApplyPostfix if postfix => named_child(node, "operand").ok(),
        RakuAstClass::ApplyListInfix => {
            let field = node.fields.iter().find(|f| f.name == Some("operands"))?;
            match &field.value {
                RakuAstFieldValue::List(items) => items.first().and_then(rakuast_node_of),
                _ => None,
            }
        }
        _ => None,
    }
}

/// The node at the end of the chain of leading operands, and how long the
/// chain is.
// Cost: O(d), d = depth of the chain.
fn leftmost(node: &RakuAstNode, postfix: bool) -> (&RakuAstNode, usize) {
    let mut current = node;
    let mut depth = 0;
    while let Some(next) = leading_operand(current, postfix) {
        current = next;
        depth += 1;
    }
    (current, depth)
}

/// `node` with the end of its chain of leading operands replaced.
// Cost: O(d), d = depth of the chain.
fn replace_leftmost(node: &RakuAstNode, replacement: &RakuAstNode) -> RakuAstNode {
    if leading_operand(node, true).is_none() {
        return replacement.clone();
    }
    let leading_field = match node.class {
        RakuAstClass::ApplyInfix => "left",
        RakuAstClass::ApplyPostfix => "operand",
        _ => "operands",
    };
    let fields = node
        .fields
        .iter()
        .map(|field| {
            if field.name != Some(leading_field) {
                return field.clone();
            }
            let value = match &field.value {
                RakuAstFieldValue::Node(child) => match rakuast_node_of(child) {
                    Some(child) => RakuAstFieldValue::Node(Item::rakuast(Box::new(
                        replace_leftmost(child, replacement),
                    ))),
                    None => field.value.clone(),
                },
                RakuAstFieldValue::List(items) => RakuAstFieldValue::List(
                    items
                        .iter()
                        .enumerate()
                        .map(|(at, item)| match (at, rakuast_node_of(item)) {
                            (0, Some(first)) => {
                                Item::rakuast(Box::new(replace_leftmost(first, replacement)))
                            }
                            _ => item.clone(),
                        })
                        .collect(),
                ),
                other => other.clone(),
            };
            RakuAstField {
                name: field.name,
                value,
            }
        })
        .collect();
    RakuAstNode {
        origin: Default::default(),
        class: node.class,
        fields,
    }
}

/// The variable a declaration or assignment statement names, as the parser
/// spells it (`x`, `@a`, `%h`).
// Cost: O(1).
/// A declaration written without an initializer (`my $k` of `my $k.defined`),
/// whose tail may hold a tight operator on its spine.
// Cost: O(f), f = fields of the node.
fn is_bare_declaration(node: &RakuAstNode) -> bool {
    node.class == RakuAstClass::VarDeclarationSimple
        && !node.fields.iter().any(|f| f.name == Some("initializer"))
}

/// The infixes on the spine of a tail after an assignment are the loose
/// word-logicals: a tight `^^` binds inside the assigned value, so a `^^`
/// there was written as the loose `xor` (`my $y = 1 xor 2`), which rakudo
/// keeps as `Infix("xor")` (#18340).
// Cost: O(d), d = depth of the spine.
fn spell_loose_xor(node: &mut RakuAstNode) {
    if !matches!(
        node.class,
        RakuAstClass::ApplyInfix | RakuAstClass::ApplyListInfix
    ) {
        return;
    }
    super::infix_origins::with_child(node, "infix", |infix| {
        if infix.class == RakuAstClass::Infix
            && super::infix_origins::leaf_text(infix).as_deref() == Some("^^")
        {
            super::infix_origins::set_leaf_text(infix, "xor");
        }
    });
    if node.class == RakuAstClass::ApplyInfix {
        super::infix_origins::with_child(node, "left", spell_loose_xor);
        return;
    }
    // A list infix's leading operand is the first of its operands.
    let Some(RakuAstFieldValue::List(items)) = node
        .fields
        .iter_mut()
        .find(|f| f.name == Some("operands"))
        .map(|f| &mut f.value)
    else {
        return;
    };
    if let Some(first) = items.first_mut()
        && let Some(held) = rakuast_node_of(first)
    {
        let mut held = held.clone();
        spell_loose_xor(&mut held);
        *first = Item::rakuast(Box::new(held));
    }
}

/// The `Infix` of a list-associative application whose leading operand is
/// `first`: a `^^` after an unparenthesized assignment (`$x = 1 xor 2`) can
/// only be the loose `xor`, since a tight `^^` binds inside the assigned value
/// (#18340).
// Cost: O(1).
pub(super) fn list_infix_operator(
    op: &crate::token_kind::TokenKind,
    first: &crate::ast::Expr,
) -> RakuAstNode {
    let mut infix = super::view::operator_node(RakuAstClass::Infix, op);
    if *op == crate::token_kind::TokenKind::XorXor
        && match first {
            crate::ast::Expr::AssignExpr { .. } => true,
            // A `.AST` parse keeps the assignment as written.
            crate::ast::Expr::Ast(node) => {
                matches!(node.as_ref(), crate::ast::parsed::ParsedExpr::Assign(_))
            }
            _ => false,
        }
    {
        super::infix_origins::set_leaf_text(&mut infix, "xor");
    }
    infix
}

/// The node of `read`, the expression that reads what `head` declares.
// Cost: O(k), k = length of the name.
fn head_read_node(
    names: &NameScope,
    head: &Stmt,
    read: &Expr,
) -> Result<RakuAstNode, ParseFailure> {
    match declared_variable(head) {
        Some((sigil, name)) if crate::ast::anon_state::is_declared(name) => {
            Ok(anonymous_declaration(None, sigil, None))
        }
        Some((_, "__ANON_STATE#")) => Ok(anonymous_declaration(None, "$", None)),
        Some((sigil, name)) if !matches!(read, Expr::BareWord(_)) => Ok(var_lexical(sigil, name)),
        _ => view_expr(names, read),
    }
}

fn declared_variable(head: &Stmt) -> Option<(&str, &str)> {
    crate::ast::decl_tail::head_name(head).map(split_sigil)
}

/// A head and its loose tail as the one expression they were written as.
// Cost: O(n), n = size of the statement.
pub(super) fn view_node(
    names: &NameScope,
    head: &Stmt,
    tail: &Expr,
) -> Result<RakuAstNode, ParseFailure> {
    (|| {
        if let Some(read) = crate::ast::decl_tail::head_read(head) {
            // The head is converted first, as it is written first: a term of
            // the tail copied during its conversion then finds the head's
            // terms already placed, not free to take (#18578).
            let operand = if let Some(expr) = compound_assignment_expr(head) {
                view_expr(names, expr)?
            } else {
                let statement = view_stmt(names, head)?.ok_or_else(unsupported_statement)?;
                super::view::expression_of(&statement).ok_or_else(unsupported_statement)?
            };
            let converted = view_expr(names, tail)?;
            let (bottom, depth) = leftmost(&converted, true);
            // The tail must start with a re-read of the variable the head declares.
            let reread = head_read_node(names, head, &read)?;
            if depth == 0 || *bottom != reread {
                return Err(unsupported_statement());
            }
            let mut node = replace_leftmost(&converted, &operand);
            if !is_bare_declaration(&operand) {
                spell_loose_xor(&mut node);
            }
            return Ok(node);
        }
        if crate::ast::decl_tail::is_attribute(head) {
            let statement = view_stmt(names, head)?.ok_or_else(unsupported_statement)?;
            let operand = expression_of(&statement).ok_or_else(unsupported_statement)?;
            let converted = view_expr(names, tail)?;
            let (bottom, depth) = leftmost(&converted, true);
            if depth == 0 || *bottom != attribute_seed(names)? {
                return Err(unsupported_statement());
            }
            return Ok(replace_leftmost(&converted, &operand));
        }

        let converted = view_expr(names, tail)?;
        let decl =
            crate::ast::decl_tail::signature_declaration(head).ok_or_else(unsupported_statement)?;
        let declaration = super::signature_decl::view_node(names, decl)?;
        replace_group_seed(&converted, &declaration).ok_or_else(unsupported_statement)
    })()
}

/// `my Int $c .= new(), 5, 6`: the `.=` declaration and each further list
/// item as the parser kept them. RakuAST has one comma application whose first
/// operand is the declaration.
// Cost: O(n), n = size of the statement.
pub(super) fn view_call_assign_list(
    names: &NameScope,
    head: &Stmt,
    items: &[Expr],
) -> Result<RakuAstNode, ParseFailure> {
    let (sigil, name) = declared_variable(head).ok_or_else(unsupported_statement)?;
    let [first_item, rest @ ..] = items else {
        return Err(unsupported_statement());
    };
    let first = view_expr(names, first_item)?;
    if leftmost(&first, true).0 == &var_lexical(sigil, name) {
        // A postfix chain over the declared variable, not a list item.
        return Err(unsupported_statement());
    }
    let statement = view_stmt(names, head)?.ok_or_else(unsupported_statement)?;
    let declaration = expression_of(&statement).ok_or_else(unsupported_statement)?;
    let mut operands = vec![Item::rakuast(Box::new(declaration))];
    operands.push(Item::rakuast(Box::new(first)));
    for item in rest {
        operands.push(Item::rakuast(Box::new(view_expr(names, item)?)));
    }
    Ok(RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::ApplyListInfix,
        fields: vec![
            node_field(Some("infix"), plain_infix(",")),
            RakuAstField {
                name: Some("operands"),
                value: RakuAstFieldValue::List(operands),
            },
        ],
    })
}

// Cost: O(d), d = depth of the left operand chain.
fn replace_group_seed(node: &RakuAstNode, declaration: &RakuAstNode) -> Option<RakuAstNode> {
    let leading = leading_operand(node, false)?;
    if is_comma_list(leading) {
        return replace_leading(node, declaration);
    }
    let replaced = replace_group_seed(leading, declaration)?;
    replace_leading(node, &replaced)
}

// Cost: O(d), d = depth of the left operand chain.
fn replace_signature_operand(node: &RakuAstNode, seed: &RakuAstNode) -> Option<RakuAstNode> {
    let leading = leading_operand(node, false)?;
    if leading.class == RakuAstClass::VarDeclarationSignature {
        return replace_leading(node, seed);
    }
    let replaced = replace_signature_operand(leading, seed)?;
    replace_leading(node, &replaced)
}

// Cost: O(n), n = number of operands in the list node.
fn replace_leading(node: &RakuAstNode, replacement: &RakuAstNode) -> Option<RakuAstNode> {
    let field_name = match node.class {
        RakuAstClass::ApplyInfix => "left",
        RakuAstClass::ApplyListInfix => "operands",
        _ => return None,
    };
    let fields = node
        .fields
        .iter()
        .map(|field| {
            if field.name != Some(field_name) {
                return Some(field.clone());
            }
            let value = match (&field.value, node.class) {
                (RakuAstFieldValue::Node(_), RakuAstClass::ApplyInfix) => {
                    RakuAstFieldValue::Node(Item::rakuast(Box::new(replacement.clone())))
                }
                (RakuAstFieldValue::List(items), RakuAstClass::ApplyListInfix) => {
                    let mut items = items.clone();
                    let first = items.first_mut()?;
                    *first = Item::rakuast(Box::new(replacement.clone()));
                    RakuAstFieldValue::List(items)
                }
                _ => return None,
            };
            Some(RakuAstField {
                name: field.name,
                value,
            })
        })
        .collect::<Option<Vec<_>>>()?;
    Some(RakuAstNode {
        origin: Default::default(),
        class: node.class,
        fields,
    })
}

// Cost: O(1).
fn is_comma_list(node: &RakuAstNode) -> bool {
    if node.class != RakuAstClass::ApplyListInfix {
        return false;
    }
    let Some(infix) = node.fields.iter().find(|field| field.name == Some("infix")) else {
        return false;
    };
    let RakuAstFieldValue::Node(value) = &infix.value else {
        return false;
    };
    let ItemView::RakuAst(infix) = value.view() else {
        return false;
    };
    matches!(infix.fields.first(), Some(RakuAstField {
        value: RakuAstFieldValue::Node(value), ..
    }) if matches!(value.view(), ItemView::Str(op) if op == ","))
}

// Cost: O(1).
fn compound_assignment_expr(head: &Stmt) -> Option<&crate::ast::Expr> {
    match head {
        Stmt::Expr(expr @ crate::ast::Expr::CompoundAssign { .. }) => Some(expr),
        _ => None,
    }
}

/// The node of the `Nil` a tail holds in place of an attribute declaration.
// Cost: O(1).
fn attribute_seed(names: &NameScope) -> Result<RakuAstNode, ParseFailure> {
    view_expr(names, &crate::ast::decl_tail::attribute_seed())
}

fn unsupported_statement() -> ParseFailure {
    super::view::unsupported("a declaration with a loose tail")
}

/// Whether `node` is a rightward feed out of a declaration with a `will` trait
/// (`my $x will leave { ... } = 5 ==> f()`), whose phasers belong to the scope
/// the statement is in: an operand of the feed has a scope of its own.
// Cost: O(d + t), d = depth of the chain, t = traits of the declaration.
pub(super) fn feeds_will_declaration(node: &RakuAstNode) -> bool {
    let rightward = named_child(node, "infix").is_ok_and(|infix| {
        infix.class == RakuAstClass::Feed
            && super::infix_origins::leaf_text(infix).is_some_and(|op| op == "==>")
    });
    if !rightward {
        return false;
    }
    let (bottom, _) = leftmost(node, false);
    bottom.class == RakuAstClass::VarDeclarationSimple
        && bottom.fields.iter().any(|field| {
            field.name == Some("traits")
                && matches!(&field.value, RakuAstFieldValue::List(traits)
                    if traits.iter().filter_map(rakuast_node_of).any(|t| t.class == RakuAstClass::TraitWill))
        })
}

/// An expression node whose leading operand is a declaration or an assignment
/// to a variable, as the parser's `SyntheticBlock([declaration, Expr(tail)])`.
// Cost: O(n), n = size of the node.
pub(super) fn lower(names: &NameScope, node: &RakuAstNode) -> Option<Result<Stmt, ParseFailure>> {
    let (bottom, depth) = leftmost(node, false);
    let is_declaration = matches!(
        bottom.class,
        RakuAstClass::VarDeclarationSimple
            | RakuAstClass::VarDeclarationTerm
            | RakuAstClass::VarDeclarationConstant
    );
    let is_compound_assignment = bottom.class == RakuAstClass::ApplyInfix
        && super::lower::infix_is_compound_assignment(bottom);
    let is_signature_declaration = bottom.class == RakuAstClass::VarDeclarationSignature;
    if depth == 0 || (!is_declaration && !is_compound_assignment && !is_signature_declaration) {
        return None;
    }
    let head = if is_signature_declaration {
        // The declaration as written: the seed reads its variables.
        match super::lower::lower_stmt_kept(names, bottom) {
            Ok(head) => head,
            Err(error) => return Some(Err(error)),
        }
    } else if is_declaration {
        match lower_stmt(names, bottom) {
            Ok(head) => head,
            Err(error) => return Some(Err(error)),
        }
    } else {
        match lower_expr(names, bottom) {
            Ok(expr) => Stmt::Expr(expr),
            Err(error) => return Some(Err(error)),
        }
    };
    if is_signature_declaration {
        let seed = signature_seed(&head)?;
        let seed_node = match view_expr(names, &seed) {
            Ok(node) => node,
            Err(error) => return Some(Err(error)),
        };
        let Some(tail_node) = replace_signature_operand(node, &seed_node) else {
            return Some(Err(unsupported_statement()));
        };
        let tail = match lower_expr(names, &tail_node) {
            Ok(tail) => tail,
            Err(error) => return Some(Err(error)),
        };
        return Some(lower_tail(names, head, tail));
    }
    let seed = if crate::ast::decl_tail::is_attribute(&head) {
        match attribute_seed(names) {
            Ok(seed) => seed,
            Err(error) => return Some(Err(error)),
        }
    } else {
        let read = crate::ast::decl_tail::head_read(&head)?;
        match head_read_node(names, &head, &read) {
            Ok(seed) => seed,
            Err(error) => return Some(Err(error)),
        }
    };
    let tail = match lower_expr(names, &replace_leftmost(node, &seed)) {
        Ok(tail) => tail,
        Err(error) => return Some(Err(error)),
    };
    Some(lower_tail(names, head, tail))
}

// Cost: O(1).
fn lower_tail(names: &NameScope, head: Stmt, tail: Expr) -> Result<Stmt, ParseFailure> {
    super::conditional_lower::lower_parsed(
        names,
        crate::ast::parsed::ParsedStmt::DeclTail {
            head: Box::new(head),
            tail,
        },
    )
}

// Cost: O(v), v = number of variables in the grouped declaration.
fn signature_seed(head: &Stmt) -> Option<Expr> {
    let decl = crate::ast::decl_tail::signature_declaration(head)?;
    if decl.is_state || decl.is_our || decl.type_constraint.is_some() || decl.vars.is_empty() {
        return None;
    }
    let vars = decl
        .vars
        .iter()
        .map(|var| {
            if var.is_slurpy
                || var.is_optional
                || var.is_named
                || var.default.is_some()
                || var.per_var_type_constraint.is_some()
                || var.where_constraint.is_some()
                || var.sigilless
                || var.literal_value.is_some()
                || var.param_trait.is_some()
            {
                return None;
            }
            Some(if let Some(name) = var.name.strip_prefix('@') {
                Expr::ArrayVar(name.to_string())
            } else if let Some(name) = var.name.strip_prefix('%') {
                Expr::HashVar(name.to_string())
            } else if var.name.starts_with('&') {
                return None;
            } else {
                Expr::Var(var.name.clone())
            })
        })
        .collect::<Option<Vec<_>>>()?;
    Some(Expr::ArrayLiteral(vars))
}
