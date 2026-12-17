//! Origins below a routine or package declaration (ADR-10723 Stage 2): its
//! `Name`, a routine's `Signature` and `Parameter`s, and its `Block` /
//! `Blockoid` / `StatementList`, from the positions the parser recorded on
//! `Stmt::SubDecl` / `Stmt::MethodDecl` / `Stmt::ClassDecl` / `Stmt::RoleDecl`.

use super::{RakuAstClass, RakuAstFieldValue, RakuAstNode};
use crate::ast::parse_failure::ParseFailure;
use crate::ast::parsed::{BlockSpans, RoutineSpans, TraitSpans, TypeDeclSpans};
use crate::ast::{ParamDef, Stmt};
use crate::value::{Value, ValueView};

/// Give the parts of `node` (a `Sub`, `Method` or `Submethod` built from
/// `params`) the origins in `spans`.
// Cost: O(f + p), f = fields of the routine node, p = parameters.
pub(super) fn apply(node: &mut RakuAstNode, spans: Option<&RoutineSpans>, params: &[ParamDef]) {
    let Some(spans) = spans else {
        return;
    };
    with_child(node, "name", |name| {
        super::origin::set_span(name, spans.name);
        super::name_quote_origins::place(name, spans.name);
    });
    // An empty `()` the node leaves out still has a range.
    if spans.signature.is_some() && !node.fields.iter().any(|f| f.name == Some("signature")) {
        super::empty_fields::set_span(node, "signature", spans.signature);
    }
    with_child(node, "signature", |signature| {
        super::origin::set_span(signature, spans.signature);
        parameters(signature, params);
        with_child(signature, "returns", |ty| type_origin(ty, spans.returns));
    });
    with_child(node, "body", |blockoid| {
        super::origin::set_span(blockoid, spans.block.blockoid);
        if let Some(field) = blockoid.fields.first_mut() {
            with_value(&mut field.value, |list| {
                super::origin::set_span(list, spans.block.list)
            });
        }
    });
}

/// The `Signature` of an anonymous `sub` / `method` built from `params`
/// (which has no [`RoutineSpans`]), each `Parameter` given the origin the
/// parser recorded for it.
// Cost: O(p), p = parameters.
/// `role P[$x, *@t]`: the parameters of a role's parameterization are
/// placed as a routine's are, and the signature runs from the first to the
/// end of the last.
// Cost: O(p), p = parameters.
pub(super) fn role_parameterization(signature: &mut RakuAstNode, params: &[ParamDef]) {
    parameters(signature, params);
    if let (Some(first), Some(last)) = (params.first(), params.last())
        && first.spans.param.is_some()
        && last.spans.param.is_some()
    {
        super::origin::set_span(
            signature,
            crate::ast::SrcSpan::new(
                first.spans.param.from as usize,
                last.spans.param.to as usize,
            ),
        );
    }
}

pub(super) fn anon_signature(
    names: &crate::scope::NameScope,
    params: &[ParamDef],
    returns: Option<&str>,
) -> Result<RakuAstNode, ParseFailure> {
    let mut signature = super::view::signature(names, params, true, returns)?;
    parameters(&mut signature, params);
    // The signature runs from the first parameter to the end of the last.
    if let (Some(first), Some(last)) = (params.first(), params.last())
        && first.spans.param.is_some()
        && last.spans.param.is_some()
    {
        super::origin::set_span(
            &mut signature,
            crate::ast::SrcSpan::new(
                first.spans.param.from as usize,
                last.spans.param.to as usize,
            ),
        );
    }
    Ok(signature)
}

/// Give the traits of `node` (a routine whose `traits` list was rebuilt from
/// the `.AST` parse's trait records, one per record) the origins in `spans`:
/// the trait, and the name or type it names.
// Cost: O(t), t = traits.
pub(super) fn traits(node: &mut RakuAstNode, spans: Option<&RoutineSpans>) {
    let Some(spans) = spans else {
        return;
    };
    list_origins(node, "traits", &spans.traits);
}

/// Give the trait nodes in `node`'s list field `field` the origins in `spans`,
/// when there is one per trait.
// Cost: O(t), t = traits.
fn list_origins(node: &mut RakuAstNode, field: &str, spans: &[TraitSpans]) {
    let Some(field) = node.fields.iter_mut().find(|f| f.name == Some(field)) else {
        return;
    };
    let RakuAstFieldValue::List(nodes) = &mut field.value else {
        return;
    };
    if nodes.len() != spans.len() {
        return;
    }
    for (value, at) in nodes.iter_mut().zip(spans) {
        let ValueView::RakuAst(trait_node) = value.view() else {
            continue;
        };
        let mut trait_node = RakuAstNode::clone(trait_node);
        super::origin::set_span(&mut trait_node, at.whole);
        // The trait's name (`Trait::Is`) or type (`Trait::Returns`, `::Of`).
        if let Some(first) = trait_node.fields.first_mut() {
            with_value(&mut first.value, |named| type_origin(named, at.name));
        }
        if trait_node.class == RakuAstClass::TraitHandles {
            super::package_trait_origins::handles_term(&mut trait_node, at.whole);
        }
        trait_argument(&mut trait_node, at);
        *value = Value::rakuast(Box::new(trait_node));
    }
}

/// `is DEPRECATED("x")` / `is Tag(:tag<m>)`: the parentheses written right
/// after the trait's name, to its end, are its argument. Their text is parsed
/// again as a fragment, whose ranges are copied onto the argument.
// Cost: O(n), n = length of the argument's text, plus the parse of it.
fn trait_argument(trait_node: &mut RakuAstNode, at: &TraitSpans) {
    let (Some(name_end), whole_end) = (
        at.name.is_some().then_some(at.name.to as usize),
        at.whole.to as usize,
    ) else {
        return;
    };
    let Some(text) =
        super::unit_source::with_text(crate::ast::SrcSpan::new(name_end, whole_end), |t| {
            (t.starts_with('(') && t.ends_with(')')).then(|| t.to_string())
        })
    else {
        return;
    };
    with_child(trait_node, "argument", |argument| {
        if argument.class == RakuAstClass::CircumfixParentheses && argument.origin.0.is_none() {
            super::fragment_origins::expression(
                &crate::scope::NameScope::default(),
                argument,
                &text,
                name_end,
            );
            // The statement inside the parentheses spans their text.
            super::list_origins::circumfix(argument);
        }
    });
}

/// Give the package `statement` declares (a `Class`, `Grammar` or `Role`
/// under the `Statement::Expression` converted from `stmt`) its name's and
/// block's origins.
// Cost: O(f), f = fields of the nodes on the path.
pub(super) fn package_origins(
    names: &crate::scope::NameScope,
    statement: &mut RakuAstNode,
    stmt: &Stmt,
) {
    if super::finalize::executing() {
        return;
    }
    let stmt = match stmt {
        Stmt::Ast(node) => node.inner_stmt().unwrap_or(stmt),
        _ => stmt,
    };
    if let Stmt::EnumDecl { spans, .. } | Stmt::SubsetDecl { spans, .. } = stmt {
        if let Some(spans) = spans.as_deref() {
            type_decl_origins(statement, spans);
        }
        return;
    }
    let (Stmt::ClassDecl { spans, .. }
    | Stmt::RoleDecl { spans, .. }
    | Stmt::Package { spans, .. }) = stmt
    else {
        return;
    };
    let Some(spans) = spans.as_deref() else {
        return;
    };
    // `unit class C;` holds the rest of the unit as its body.
    let unit = super::unit_span::unit_body(stmt)
        .and_then(|body| super::unit_span::package_spans(Some(spans), body));
    let spans = unit.as_deref().unwrap_or(spans);
    let mut block = spans.block;
    // A role's body is the block its type parameters belong to, and Rakudo
    // starts it at the role's name (`R[::T] { }`).
    if matches!(stmt, Stmt::RoleDecl { .. }) && spans.name.is_some() && block.span.is_some() {
        block.span = crate::ast::SrcSpan::new(spans.name.from as usize, block.span.to as usize);
    }
    with_child(statement, "expression", |decl| {
        // A name's adverbs (`E:ver<1>`) are part of the `Name`.
        let mut name_end = spans.name.to as usize;
        with_child(decl, "name", |name| {
            if !spans.name.is_some() {
                return;
            }
            name_end = super::package_trait_origins::name_adverbs(name, name_end);
            super::origin::set_span(
                name,
                crate::ast::SrcSpan::new(spans.name.from as usize, name_end),
            )
        });
        with_child(decl, "body", |body| block_origins(body, block));
        super::also_origins::place(decl);
        // The traits are written between the name and the block.
        if spans.name.is_some() && spans.block.blockoid.is_some() {
            super::package_trait_origins::apply(
                names,
                decl,
                crate::ast::SrcSpan::new(name_end, spans.block.blockoid.from as usize),
            );
        }
        // Rakudo's package block starts at the first trait, which it visits.
        if !matches!(stmt, Stmt::RoleDecl { .. }) && block.span.is_some() {
            let header = if spans.name.is_some() && spans.block.blockoid.is_some() {
                crate::ast::SrcSpan::new(name_end, spans.block.blockoid.from as usize)
            } else {
                crate::ast::SrcSpan::NONE
            };
            super::package_trait_origins::block_from_first_trait(decl, block.span, header);
        }
    });
}

/// Give the `Type::Enum` / `Type::Subset` `statement` declares its name's
/// origin, and a subset's `Trait::Of` / `Trait::Is` (`is export`, the only
/// `is` trait a subset keeps) the origins of its `of TYPE` / `is export`.
// Cost: O(f + t), f = fields of the declaration, t = its traits.
fn type_decl_origins(statement: &mut RakuAstNode, spans: &TypeDeclSpans) {
    with_child(statement, "expression", |decl| {
        with_child(decl, "name", |name| {
            super::origin::set_span(name, spans.name)
        });
        let Some(field) = decl.fields.iter_mut().find(|f| f.name == Some("traits")) else {
            return;
        };
        let RakuAstFieldValue::List(traits) = &mut field.value else {
            return;
        };
        for value in traits.iter_mut() {
            let ValueView::RakuAst(node) = value.view() else {
                continue;
            };
            let at = match node.class {
                RakuAstClass::TraitOf => spans.of,
                RakuAstClass::TraitIs => spans.export,
                _ => continue,
            };
            let mut node = RakuAstNode::clone(node);
            super::origin::set_span(&mut node, at.whole);
            if let Some(first) = node.fields.first_mut() {
                with_value(&mut first.value, |named| type_origin(named, at.name));
            }
            *value = Value::rakuast(Box::new(node));
        }
    });
}

/// Give a `Block` over a `Blockoid` over a `StatementList` the three origins
/// in `spans`.
// Cost: O(1).
pub(super) fn block_origins(block: &mut RakuAstNode, spans: BlockSpans) {
    super::origin::set_span(block, spans.span);
    with_child(block, "body", |blockoid| {
        super::origin::set_span(blockoid, spans.blockoid);
        if let Some(field) = blockoid.fields.first_mut() {
            with_value(&mut field.value, |list| {
                super::origin::set_span(list, spans.list)
            });
        }
    });
}

/// Give each `Parameter` of `signature` the origin of the parameter it was
/// built from, when there is one node per parameter.
// Cost: O(p), p = parameters.
pub(super) fn parameters(signature: &mut RakuAstNode, params: &[ParamDef]) {
    let Some(field) = signature
        .fields
        .iter_mut()
        .find(|f| f.name == Some("parameters"))
    else {
        return;
    };
    let RakuAstFieldValue::List(nodes) = &mut field.value else {
        return;
    };
    if nodes.len() != params.len() {
        return;
    }
    for (value, param) in nodes.iter_mut().zip(params) {
        let ValueView::RakuAst(node) = value.view() else {
            continue;
        };
        let mut node = RakuAstNode::clone(node);
        parameter(
            &mut node,
            param.spans.param,
            alias_target(param),
            param.spans.type_,
        );
        list_origins(&mut node, "traits", &param.spans.traits);
        super::param_default_origins::place(&mut node, param.spans.param);
        if let Some(inner) = &param.sub_signature {
            sub_signature(&mut node, inner);
        }
        *value = Value::rakuast(Box::new(node));
    }
}

/// `:key($k)`: a renamed named parameter is one `Parameter` whose target is
/// the variable at the end of the alias chain.
// Cost: O(a), a = levels of the alias chain.
fn alias_target(param: &ParamDef) -> crate::ast::SrcSpan {
    let mut cur = param;
    while cur.named
        && cur.named_alias
        && let Some([next]) = cur.sub_signature.as_deref()
    {
        cur = next;
    }
    if cur.spans.target.is_some() {
        cur.spans.target
    } else {
        param.spans.target
    }
}

/// `($a, $b)`: the `sub-signature` of a destructuring parameter runs from its
/// first parameter to its last, inside the brackets.
// Cost: O(p), p = parameters of the sub-signature, nested ones included.
fn sub_signature(node: &mut RakuAstNode, params: &[ParamDef]) {
    let (Some(first), Some(last)) = (params.first(), params.last()) else {
        return;
    };
    if !first.spans.param.is_some() || !last.spans.param.is_some() {
        return;
    }
    let whole = crate::ast::SrcSpan::new(
        first.spans.param.from as usize,
        last.spans.param.to as usize,
    );
    with_child(node, "sub-signature", |signature| {
        parameters(signature, params);
        super::origin::set_span(signature, whole);
    });
}

/// Give the `signature` of the pointy block `block` of a `for` loop
/// (`for @a -> $x, $y { }`) the ranges the parser recorded for its
/// parameters, and the signature the span from the first to the last.
// Cost: O(p + size of the body), p = parameters.
pub(super) fn for_pointy_block(
    names: &crate::scope::NameScope,
    params: &[ParamDef],
    body: &[crate::ast::Stmt],
) -> Result<RakuAstNode, ParseFailure> {
    let mut block = super::view::pointy_block(names, params, body, None)?;
    place_signature(&mut block, params);
    Ok(block)
}

// Cost: O(p), p = parameters.
fn place_signature(block: &mut RakuAstNode, params: &[ParamDef]) {
    let (Some(first), Some(last)) = (params.first(), params.last()) else {
        return;
    };
    if !first.spans.param.is_some() || !last.spans.param.is_some() {
        return;
    }
    let whole = crate::ast::SrcSpan::new(
        first.spans.param.from as usize,
        last.spans.param.to as usize,
    );
    with_child(block, "signature", |signature| {
        parameters(signature, params);
        super::origin::set_span(signature, whole);
    });
}

/// Give a `Parameter`, its target and its type the origins of the text they
/// were written at.
// Cost: O(d), d = nesting of the type nodes.
pub(super) fn parameter(
    node: &mut RakuAstNode,
    param: crate::ast::SrcSpan,
    target_span: crate::ast::SrcSpan,
    type_span: crate::ast::SrcSpan,
) {
    super::origin::set_span(node, param);
    with_child(node, "target", |target| {
        super::origin::set_span(target, target_span);
        // `\x`: a `ParameterTarget::Term` over the term's `Name`.
        if target.class == RakuAstClass::ParameterTargetTerm
            && let Some(field) = target.fields.first_mut()
        {
            with_value(&mut field.value, |name| {
                super::origin::set_span(name, target_span)
            });
        }
    });
    with_child(node, "type", |ty| type_origin(ty, type_span));
}

/// Give a parameter's type, and the type and name nodes it wraps
/// (`Type::Definedness` over `Type::Simple` over `Name`), the range the type
/// was written at.
// Cost: O(d), d = nesting of the type nodes.
pub(super) fn type_origin(ty: &mut RakuAstNode, span: crate::ast::SrcSpan) {
    if !span.is_some() || ty.origin.0.is_some() {
        return;
    }
    super::origin::set_span(ty, span);
    if ty.class == RakuAstClass::TypeParameterized {
        super::type_origins::parameterized(ty, span);
        return;
    }
    if ty.class == RakuAstClass::TypeCoercion {
        super::type_origins::coercion(ty, span);
        return;
    }
    // `Int:D`: the inner `Type::Simple` spans all of it, its `Name` only the
    // name before the smiley.
    let smiled = matches!(
        ty.class,
        RakuAstClass::TypeDefinedness | RakuAstClass::TypeAnyDefinedness
    );
    let name_end = smiled.then(|| smiley_start(span)).flatten();
    if (smiled || ty.class == RakuAstClass::TypeSimple)
        && let Some(field) = ty.fields.first_mut()
    {
        with_value(&mut field.value, |inner| type_origin(inner, span));
        if let Some(end) = name_end {
            with_value(&mut field.value, |simple| {
                if let Some(name) = simple.fields.first_mut() {
                    with_value(&mut name.value, |name| {
                        name.origin = Default::default();
                        super::origin::set_span(
                            name,
                            crate::ast::SrcSpan::new(span.from as usize, end),
                        )
                    });
                }
            });
        }
    }
}

/// Where the smiley (`:D`, `:U`, `:_`) of the type written at `span` starts.
// Cost: O(n), n = length of the written type.
fn smiley_start(span: crate::ast::SrcSpan) -> Option<usize> {
    super::unit_source::with_text(span, |written| {
        let at = written.len().checked_sub(2)?;
        let smiley = written.get(at..)?;
        matches!(smiley, ":D" | ":U" | ":_").then_some(span.from as usize + at)
    })
}

/// Apply `f` to the node held in `node`'s field `name`, if it holds one.
// Cost: O(f), f = fields of `node`.
fn with_child(node: &mut RakuAstNode, name: &str, f: impl FnOnce(&mut RakuAstNode)) {
    if let Some(field) = node.fields.iter_mut().find(|f| f.name == Some(name)) {
        with_value(&mut field.value, f);
    }
}

/// Apply `f` to the node a field value holds, if it holds one.
// Cost: O(1) plus `f`.
fn with_value(value: &mut RakuAstFieldValue, f: impl FnOnce(&mut RakuAstNode)) {
    let RakuAstFieldValue::Node(held) = value else {
        return;
    };
    let ValueView::RakuAst(node) = held.view() else {
        return;
    };
    let mut node = RakuAstNode::clone(node);
    f(&mut node);
    *held = Value::rakuast(Box::new(node));
}

/// Whether a `for` block's parameters are `default-rw` (`<->`). The parser's
/// block flag is also true when a parameter is written `is rw`; that
/// parameter then carries the trait itself.
// Cost: O(p), p = parameters.
pub(super) fn default_rw(rw_block: bool, defs: &[crate::ast::ParamDef]) -> bool {
    rw_block && !defs.iter().any(|p| p.traits.iter().any(|t| t == "rw"))
}
