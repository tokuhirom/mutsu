//! `temp` / `let` in RakuAST, measured on rakudo 2026.09.
//!
//! Both are a prefix operator over an lvalue: `temp $x` is
//! `ApplyPrefix(Prefix "temp", Var::Lexical)`, an assignment around it is the
//! ordinary `ApplyInfix(ApplyPrefix, Assignment, value)`, a compound one a
//! `MetaInfix::Assign`, and `temp my $x = 1` puts the declaration under the
//! prefix. The parser saves the variable in a `Stmt::Let` and assigns inside
//! it (see `ast::temporize`); this module renders that as the prefix node and
//! rebuilds the same statement from it.

use super::lower::{
    infix_is_assignment, infix_is_compound_assignment, lower_compound_assign_expr,
    lower_dotty_assign, lower_expr, lower_var_decl, named_child, named_child_or_positional,
    positional_leaf, unsupported,
};
use super::view::{leaf_field, node_field, view_expr};
use super::{RakuAstClass, RakuAstNode};
use crate::ast::parse_failure::ParseFailure;
use crate::ast::temporize::{self, Assigned, Target, Temporized};
use crate::ast::{Expr, Stmt};
use crate::rakuast::{Item, ItemView};
use crate::scope::NameScope;

/// `ApplyPrefix(Prefix "temp" | "let", operand)`.
fn prefix_node(is_temp: bool, operand: RakuAstNode) -> RakuAstNode {
    RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::ApplyPrefix,
        fields: vec![
            node_field(
                Some("prefix"),
                RakuAstNode {
                    origin: Default::default(),
                    class: RakuAstClass::Prefix,
                    fields: vec![leaf_field(
                        None,
                        Item::str(if is_temp { "temp" } else { "let" }.to_string()),
                    )],
                },
            ),
            node_field(Some("operand"), operand),
        ],
    }
}

/// The lvalue under the prefix.
fn operand_node(names: &NameScope, target: &Target) -> Result<RakuAstNode, ParseFailure> {
    match target {
        Target::Variable(key) => view_expr(names, &temporize::variable_expr(key)),
        Target::Undefine(key) => view_expr(
            names,
            &Expr::Call {
                name: crate::symbol::Symbol::intern("undefine"),
                args: vec![temporize::variable_expr(key)],
                listop: false,
            },
        ),
        Target::Element(element) | Target::NoContainer(element) => view_expr(names, element),
        // Only a compound assignment follows it, whose own target is viewed.
        Target::Method(_) => Err(super::view::unsupported("temp over a method call")),
    }
}

/// Whether the target is a scalar: rakudo marks only a scalar variable's
/// assignment `:item`.
fn is_scalar_variable(target: &Target) -> bool {
    matches!(target, Target::Variable(key) if !key.starts_with(['@', '%']))
}

/// `temp my $x`: the declaration under a `temp` prefix.
// Cost: O(n), n = size of the declaration.
pub(super) fn view_declaration(
    names: &NameScope,
    decl: &Stmt,
) -> Result<RakuAstNode, ParseFailure> {
    Ok(prefix_node(
        true,
        view_expr(names, &Expr::DoStmt(Box::new(decl.clone())))?,
    ))
}

/// `temp $obj.method = value` / `temp $.attribute OP= value` as the written
/// assignment around a `temp` prefix. The parser's statement stores the
/// already-expanded writeback value for the compiler; its identity marker
/// preserves the compound operator and original left operand for this model.
// Cost: O(e), e = size of the assignment value and method arguments.
pub(super) fn view_method_assign_stmt(
    names: &NameScope,
    stmt: &Stmt,
) -> Result<RakuAstNode, ParseFailure> {
    let Stmt::TempMethodAssign {
        var_name,
        method_name,
        method_args,
        value,
        is_let,
        is_attribute,
        type_invocant,
        invocant_expr,
        method_expr,
    } = stmt
    else {
        return Err(super::view::unsupported("temp method assignment"));
    };
    let invocant = if let Some(e) = invocant_expr {
        (**e).clone()
    } else if var_name == "self" || *type_invocant {
        Expr::BareWord(var_name.clone())
    } else {
        Expr::Var(var_name.clone())
    };
    view_method_assign(
        names,
        MethodLvalue {
            invocant,
            method_name,
            method_expr: method_expr.as_deref(),
            method_args,
            is_attribute: *is_attribute,
            type_invocant: *type_invocant,
        },
        !*is_let,
        value.as_ref(),
    )
}

/// The method-call lvalue a `temp` / `let` prefix stands over.
struct MethodLvalue<'a> {
    invocant: Expr,
    method_name: &'a str,
    /// A quoted name that interpolates; `method_name` is then empty.
    method_expr: Option<&'a Expr>,
    method_args: &'a [Expr],
    is_attribute: bool,
    type_invocant: bool,
}

// Cost: O(e), e = size of the assignment value and method arguments.
fn view_method_assign(
    names: &NameScope,
    lvalue: MethodLvalue<'_>,
    is_temp: bool,
    value: Option<&Expr>,
) -> Result<RakuAstNode, ParseFailure> {
    let MethodLvalue {
        invocant,
        method_name,
        method_expr,
        method_args,
        is_attribute,
        type_invocant,
    } = lvalue;
    let target = if is_attribute {
        RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::VarAttributePublic,
            fields: vec![leaf_field(
                Some("name"),
                Item::str(format!("$.{method_name}")),
            )],
        }
    } else if let Some(name_expr) = method_expr {
        view_expr(
            names,
            &Expr::DynamicMethodCall {
                target: Box::new(invocant),
                name_expr: Box::new(name_expr.clone()),
                args: method_args.to_vec(),
                modifier: None,
                quoted: true,
            },
        )?
    } else {
        // A meta-method call keeps its `^` as the call's modifier.
        let (method_name, modifier) = match method_name.strip_prefix('^') {
            Some(meta) if type_invocant => (meta, Some('^')),
            _ => (method_name, None),
        };
        view_expr(
            names,
            &Expr::MethodCall {
                target: Box::new(invocant),
                name: crate::symbol::Symbol::intern(method_name),
                args: method_args.to_vec(),
                modifier,
                quoted: false,
                sugar: false,
            },
        )?
    };
    let left = prefix_node(is_temp, target);
    // A bare `temp $obj.m;` is the prefix alone.
    let Some(value) = value else {
        return Ok(left);
    };
    if let Expr::Binary {
        left: marked,
        op,
        right,
        ..
    } = value
        && matches!(
            marked.as_ref(),
            Expr::Unary {
                op: crate::token_kind::TokenKind::MetaAssignIdentity(_),
                ..
            }
        )
    {
        let operator = crate::op_names::token_kind_to_op_name(op);
        return super::view::compound_assignment_with_left(
            names,
            left,
            &format!("{operator}="),
            right,
        );
    }
    super::view::assignment_around(names, left, is_attribute, value)
}

/// The prefix over the lvalue, with the assignment around it.
// Cost: O(n), n = size of the lvalue and the assigned expression.
pub(super) fn view_temporized(
    names: &NameScope,
    t: &Temporized,
) -> Result<RakuAstNode, ParseFailure> {
    match &t.assigned {
        Assigned::No => Ok(prefix_node(t.is_temp, operand_node(names, &t.target)?)),
        Assigned::Plain(value) => super::view::assignment_around(
            names,
            prefix_node(t.is_temp, operand_node(names, &t.target)?),
            is_scalar_variable(&t.target),
            value,
        ),
        Assigned::Compound(Expr::CompoundAssign {
            target, op, rhs, ..
        }) => {
            let left = prefix_node(t.is_temp, view_expr(names, target)?);
            if op == crate::parser::DOTTY_ASSIGN_OP {
                super::view::dotty_assignment_with_left(names, left, rhs)
            } else {
                super::view::compound_assignment_with_left(names, left, op, rhs)
            }
        }
        Assigned::Compound(Expr::Ast(node)) => match node.as_ref() {
            crate::ast::parsed::ParsedExpr::CompoundAssign(a)
                if a.meta == crate::ast::parsed::CompoundMeta::Dotty =>
            {
                let left = prefix_node(t.is_temp, view_expr(names, &a.target)?);
                super::view::dotty_assignment_with_left(names, left, &a.source)
            }
            crate::ast::parsed::ParsedExpr::CompoundAssign(a) => {
                let left = prefix_node(t.is_temp, view_expr(names, &a.target)?);
                super::parsed_view::with_compound_meta(
                    super::view::compound_assignment_with_left(
                        names,
                        left,
                        &super::parsed_view::compound_spelling(a),
                        &a.source,
                    )?,
                    a.meta,
                )
            }
            _ => Err(super::view::unsupported(
                "temp with an unrecognised compound assignment",
            )),
        },
        Assigned::Compound(_) => Err(super::view::unsupported(
            "temp with an unrecognised compound assignment",
        )),
    }
}

/// The prefix's name when `node` is `ApplyPrefix(Prefix "temp" | "let")`.
fn temporizer(node: &RakuAstNode) -> Option<bool> {
    if node.class != RakuAstClass::ApplyPrefix {
        return None;
    }
    let prefix = named_child(node, "prefix").ok()?;
    match positional_leaf(prefix).ok()?.view() {
        ItemView::Str("temp") => Some(true),
        ItemView::Str("let") => Some(false),
        _ => None,
    }
}

/// Whether `node` is a `temp` / `let` the lowering rebuilds: the prefix
/// itself, or the assignment or dotty assignment whose left side is one.
// Cost: O(1).
pub(super) fn is_temporized(node: &RakuAstNode) -> bool {
    match node.class {
        RakuAstClass::ApplyPrefix => temporizer(node).is_some(),
        RakuAstClass::ApplyInfix | RakuAstClass::ApplyDottyInfix => {
            named_child(node, "left").is_ok_and(|left| temporizer(left).is_some())
        }
        _ => false,
    }
}

/// `node` with its `left` operand replaced.
fn with_left(node: &RakuAstNode, left: &RakuAstNode) -> RakuAstNode {
    let mut fields: Vec<_> = node
        .fields
        .iter()
        .filter(|f| f.name != Some("left"))
        .cloned()
        .collect();
    fields.insert(0, node_field(Some("left"), left.clone()));
    RakuAstNode {
        origin: Default::default(),
        class: node.class,
        fields,
    }
}

/// The `temp` / `let` statement the parser builds for `node`.
// Cost: O(n), n = size of the node.
pub(super) fn lower(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    if let Some(statement) = lower_method_assign(names, node)? {
        return Ok(statement);
    }
    let (prefix, wrapper) = match node.class {
        RakuAstClass::ApplyPrefix => (node, None),
        _ => (named_child(node, "left")?, Some(node)),
    };
    let is_temp = temporizer(prefix).ok_or_else(|| unsupported(node))?;
    let operand = named_child(prefix, "operand")?;
    // What follows the prefix: nothing, `= value`, or `OP= value`.
    enum After<'a> {
        Nothing,
        Value(Expr),
        Compound(&'a RakuAstNode),
        Dotty(&'a RakuAstNode),
    }
    let after = match wrapper {
        None => After::Nothing,
        Some(w) if w.class == RakuAstClass::ApplyDottyInfix => After::Dotty(w),
        Some(w) if infix_is_assignment(w) => {
            After::Value(lower_expr(names, named_child(w, "right")?)?)
        }
        Some(w) if infix_is_compound_assignment(w) => After::Compound(w),
        Some(_) => return Err(unsupported(node)),
    };
    // A declaration under the prefix: the declaration, then the bare save.
    if operand.class == RakuAstClass::VarDeclarationSimple {
        if !matches!(after, After::Nothing) {
            return Err(unsupported(node));
        }
        let decl = lower_var_decl(names, operand)?;
        let Stmt::VarDecl { name, .. } = &decl else {
            return Err(unsupported(node));
        };
        let saved = temporize::save(name, None, None, true);
        return Ok(Stmt::SyntheticBlock(vec![decl, saved]));
    }
    let lvalue = lower_expr(names, operand)?;
    let lower_temporized = |temporized: Temporized| {
        super::lower_parsed_stmt(
            names,
            crate::ast::parsed::ParsedStmt::Temporize(Box::new(temporized)),
        )
    };
    if let Expr::Call { name, args, .. } = &lvalue
        && *name == crate::symbol::Symbol::intern("undefine")
        && let [var] = args.as_slice()
        && let Some(name) = var.container_var_key()
        && is_temp
        && let After::Value(value) = &after
    {
        return lower_temporized(Temporized {
            is_temp: true,
            target: Target::Undefine(name),
            assigned: Assigned::Plain(value.clone()),
        });
    }
    let target = match &lvalue {
        Expr::Index { target, .. } => {
            // `temp $obj.attr<k>`: the container is what the method call yields.
            if !matches!(target.as_ref(), Expr::MethodCall { .. }) {
                temporize::base_name(target).ok_or_else(|| unsupported(node))?;
            }
            Target::Element(lvalue.clone())
        }
        // `temp 5`, `let &f`: no container to save; the prefix throws.
        other => match other.container_var_key() {
            Some(key) => Target::Variable(key),
            None => Target::NoContainer(other.clone()),
        },
    };
    // A compound or dotty assignment re-parses from the variable on: lower the
    // assignment node over the bare lvalue and run it after the save.
    let compound = match &after {
        After::Compound(w) => Some(lower_compound_assign_expr(names, &with_left(w, operand))?),
        After::Dotty(w) => Some(lower_dotty_assign(names, &with_left(w, operand), true)?),
        _ => None,
    };
    if let Some(assignment) = compound {
        if matches!(target, Target::Element(_)) && !single_level(&lvalue) {
            return Err(unsupported(node));
        }
        return lower_temporized(Temporized {
            is_temp,
            target,
            assigned: Assigned::Compound(assignment),
        });
    }
    let assigned = match after {
        After::Value(value) => Assigned::Plain(value),
        _ => Assigned::No,
    };
    lower_temporized(Temporized {
        is_temp,
        target,
        assigned,
    })
}

/// A temporary method/attribute lvalue is already represented as the source
/// prefix plus assignment. Recover its shared save/restore statement directly.
// Cost: O(e), e = size of the lvalue and assignment expression.
fn lower_method_assign(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<Option<Stmt>, ParseFailure> {
    let (prefix, wrapper) = match node.class {
        RakuAstClass::ApplyPrefix => (node, None),
        RakuAstClass::ApplyInfix | RakuAstClass::ApplyDottyInfix => {
            (named_child(node, "left")?, Some(node))
        }
        _ => return Ok(None),
    };
    let Some(is_temp) = temporizer(prefix) else {
        return Ok(None);
    };
    let operand = named_child(prefix, "operand")?;
    let mut invocant_expr = None;
    let mut method_expr = None;
    let (var_name, method_name, method_args, is_attribute, type_invocant) = if operand.class
        == RakuAstClass::VarAttributePublic
        && !operand
            .fields
            .iter()
            .any(|field| field.name == Some("args"))
    {
        let spelling = super::lower::leaf_str(operand, "name")?;
        let Some(method) = spelling.strip_prefix("$.") else {
            return Err(unsupported(node));
        };
        (
            "self".to_string(),
            method.to_string(),
            Vec::new(),
            true,
            false,
        )
    } else {
        let (target, name, args, modifier) = match lower_expr(names, operand)? {
            Expr::MethodCall {
                target,
                name,
                args,
                modifier,
                ..
            } => (target, name.resolve(), args, modifier),
            Expr::DynamicMethodCall {
                target,
                name_expr,
                args,
                modifier: None,
                quoted: true,
            } => {
                method_expr = Some(name_expr);
                (target, String::new(), args, None)
            }
            _ => return Ok(None),
        };
        let (var_name, type_invocant) = match target.as_ref() {
            Expr::Var(name) if name == "__ANON_STATE#" || name == "self" => {
                ("self".to_string(), false)
            }
            Expr::Var(name) => (name.clone(), false),
            Expr::BareWord(name) if name == "self" => ("self".to_string(), false),
            Expr::BareWord(name) => (name.clone(), true),
            // `temp @a[0].n = v`: the element is the object saved (#16165).
            Expr::Index { .. } => {
                invocant_expr = Some(target.clone());
                (String::new(), false)
            }
            // `temp &f.wrap(...)`: a call on no container; the general
            // lowering below raises X::Localizer::NoContainer, as the parser's
            // own `temp` does (#16356).
            _ => return Ok(None),
        };
        let method_name = match modifier {
            Some('^') if type_invocant => format!("^{name}"),
            _ => name,
        };
        (var_name, method_name, args, false, type_invocant)
    };
    let compound = match wrapper {
        Some(w) if is_attribute => {
            if w.class == RakuAstClass::ApplyDottyInfix {
                return Ok(None);
            }
            None
        }
        Some(w) if w.class == RakuAstClass::ApplyDottyInfix => {
            Some(lower_dotty_assign(names, &with_left(w, operand), true)?)
        }
        Some(w) if infix_is_compound_assignment(w) => {
            Some(lower_compound_assign_expr(names, &with_left(w, operand))?)
        }
        _ => None,
    };
    if let Some(assignment) = compound {
        let save = Stmt::TempMethodAssign {
            var_name,
            method_name,
            method_args,
            value: None,
            is_let: !is_temp,
            is_attribute,
            type_invocant,
            invocant_expr,
            method_expr,
        };
        return super::lower_parsed_stmt(
            names,
            crate::ast::parsed::ParsedStmt::Temporize(Box::new(Temporized {
                is_temp,
                target: Target::Method(Box::new(save)),
                assigned: Assigned::Compound(assignment),
            })),
        )
        .map(Some);
    }
    let value = match wrapper {
        // A bare `temp $obj.m;` saves without assigning.
        None => None,
        Some(wrapper) if infix_is_assignment(wrapper) => {
            Some(lower_expr(names, named_child(wrapper, "right")?)?)
        }
        Some(wrapper) if infix_is_compound_assignment(wrapper) => {
            let left = lower_expr(names, operand)?;
            let meta = named_child(wrapper, "infix")?;
            let base = match positional_leaf(named_child_or_positional(meta)?)?.view() {
                ItemView::Str(operator) => operator.to_string(),
                _ => return Err(unsupported(node)),
            };
            let compound = super::compound::op::compound_assign_op_from_name(&base)
                .ok_or_else(|| unsupported(node))?;
            let right = lower_expr(names, named_child(wrapper, "right")?)?;
            Some(super::compound::op::compound_assigned_value_expr(
                left, compound, right,
            ))
        }
        Some(_) => return Ok(None),
    };
    Ok(Some(Stmt::TempMethodAssign {
        var_name,
        method_name,
        method_args,
        value,
        is_let: !is_temp,
        is_attribute,
        type_invocant,
        invocant_expr,
        method_expr,
    }))
}

/// Whether the element is a subscript of a plain variable (`@a[1]`, `%h<k>`).
fn single_level(lvalue: &Expr) -> bool {
    matches!(
        lvalue,
        Expr::Index { target, .. }
            if matches!(target.as_ref(), Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_))
    )
}
