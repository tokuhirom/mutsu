//! A variable declaration's `is default(EXPR)` and `is TYPE` traits across
//! the RakuAST boundary.
//!
//! Measured against rakudo 2026.09, `my $x is default(3) = 5` is
//!
//! ```text
//! VarDeclaration::Simple(sigil => "$", desigilname => …,
//!   traits => (Trait::Is(name => Name.from-identifier("default"),
//!              argument => Circumfix::Parentheses(SemiList(Statement::Expression(3)))),),
//!   initializer => Initializer::Assign(5))
//! ```
//!
//! The parser keeps a declaration's traits in source order as
//! `VarDecl.custom_traits`, so the list
//! renders in that order.
//!
//! `my %h is SetHash` is `Trait::Is(type => Type::Simple(SetHash))`: rakudo
//! renders `is NAME` as a container type when `NAME` resolves to a type at
//! parse time, and the parser records it as a bare `(NAME, None)` entry. Any
//! other trait stays refused.

use super::lower::{named_child, positional_leaf};
use super::view::{name_from_identifier, node_field};
use super::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::ast::Expr;
use crate::ast::parse_failure::ParseFailure;
use crate::rakuast::{Item, ItemView};
use crate::scope::NameScope;

/// The parser's `custom_traits` entry for an `is default(…)` trait.
const DEFAULT: &str = "default";

/// A declaration's `custom_traits` entries.
type CustomTraits = Vec<(String, Option<Expr>)>;

/// The same entries as the source wrote them ([`written`]).
type WrittenTraits<'a> = std::borrow::Cow<'a, [(String, Option<Expr>)]>;

/// The trait name of `is dynamic`.
const DYNAMIC: &str = "dynamic";

/// Whether the view renders `custom_traits` entry `(name, arg)`.
pub(super) fn is_rendered(names: &NameScope, name: &str, arg: &Option<Expr>) -> bool {
    if crate::ast::routine_trait::will_phase(name).is_some()
        || crate::ast::routine_trait::does_type(name).is_some()
    {
        return arg.is_some();
    }
    match arg {
        Some(_) => name == DEFAULT || is_custom_name(name),
        None => is_container_type(names, name) || is_custom_name(name),
    }
}

/// Whether `name` is a plain trait name a program can give a variable with
/// its own `trait_mod:<is>` (`is marked`, `is checked(5)`), as opposed to an
/// internal marker or a type spelling.
fn is_custom_name(name: &str) -> bool {
    // A user trait spelled like a parser marker (`is __x`) is recorded under
    // an escape prefix (`ast::escape_user_trait`); only an unescaped `__` name
    // is a marker.
    let bare = crate::ast::unescape_user_trait(name);
    let escaped = bare.len() != name.len();
    (escaped || !bare.starts_with("__"))
        && !bare.is_empty()
        && bare
            .chars()
            .all(|c| c.is_alphanumeric() || c == '_' || c == '-')
}

/// Whether a bare `is NAME` entry is a container type (`is SetHash`).
pub(super) fn is_container_type(names: &NameScope, name: &str) -> bool {
    let base = name.split_once('[').map_or(name, |(base, _)| base);
    !base.starts_with("__") && super::bareword::names_type(names, base)
}

/// The type node for an `is NAME` declaration trait. Bracketed applications
/// keep their type arguments instead of being treated as a custom trait name.
// Cost: O(n), n = type spelling length plus type argument nodes.
pub(super) fn type_node(names: &NameScope, name: &str) -> Result<RakuAstNode, ParseFailure> {
    if name.contains('[') {
        super::type_args::parameterized_type_node(names, name, None)
    } else {
        Ok(super::bareword::simple_type_node(name))
    }
}

/// The type written for a `&` variable, whose declaration the parser gives the
/// `Callable` of it: `Int` for the `Callable[Int]` of `my Int &f`.
// Cost: O(n), n = length of the type.
pub(super) fn returned_type(constraint: String) -> String {
    constraint
        .strip_prefix("Callable[")
        .and_then(|inner| inner.strip_suffix(']'))
        .map(str::to_string)
        .unwrap_or(constraint)
}

/// A declaration's written type split into its `type` and the type of its
/// `of` trait: `my @a of Int` keeps `Int` a `Trait::Of` (`marks.type_from_of`).
// Cost: O(1).
pub(super) fn split_of<'a>(
    type_name: Option<&'a str>,
    marks: &crate::ast::var_marks::VarMarks,
) -> (Option<&'a str>, Option<&'a str>) {
    if marks.type_from_of {
        (None, type_name)
    } else {
        (type_name, None)
    }
}

/// The traits as written and the type written before the name. The parser put
/// that type into the trait of `my Str %h is SetHash` (`SetHash[Str]`).
// Cost: O(n), n = length of the type; plus O(t) for such a declaration, t =
// its traits.
pub(super) fn split<'a>(
    variable: &str,
    traits: &'a [(String, Option<Expr>)],
    type_constraint: &Option<String>,
    marks: &crate::ast::var_marks::VarMarks,
) -> (WrittenTraits<'a>, Option<String>) {
    let mut traits = std::borrow::Cow::Borrowed(traits);
    if !marks.type_in_trait {
        let mut written = marks.written_type(type_constraint).map(str::to_string);
        if variable.starts_with('&') {
            written = written.map(returned_type);
        }
        return (traits, written);
    }
    let written = traits.to_mut().iter_mut().find_map(|(name, _)| {
        let (class, of) = crate::ast::keyed_hash::split_last_arguments(name)?;
        let of = of.to_string();
        *name = class.to_string();
        Some(of)
    });
    (traits, written)
}

/// Put the `Trait::Of` of [`split_of`] first in `traits`: the parser marks it
/// only when no other trait came before the `of`.
// Cost: O(t + |of_type|), t = traits already in the list.
pub(super) fn push_of(
    names: &NameScope,
    traits: &mut Vec<Item>,
    of_type: Option<&str>,
) -> Result<(), ParseFailure> {
    if let Some(of_type) = of_type {
        traits.insert(0, of_trait(names, of_type)?);
    }
    Ok(())
}

/// `of TYPE`: a `Trait::Of` over the type.
// Cost: O(|of_type|).
pub(super) fn of_trait(names: &NameScope, of_type: &str) -> Result<Item, ParseFailure> {
    Ok(Item::rakuast(Box::new(RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::TraitOf,
        fields: vec![node_field(None, type_node(names, of_type)?)],
    })))
}

/// An attribute's `is NAME`, which is a container type (`Trait::Is(type =>
/// Type::Simple)`) when `NAME` names one at parse time.
// Cost: O(|name|).
pub(super) fn trait_is_name_or_type(
    names: &NameScope,
    name: &str,
    trait_is: impl FnOnce(&str) -> Item,
) -> Item {
    if is_container_type(names, name) {
        return Item::rakuast(Box::new(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::TraitIs,
            fields: vec![node_field(
                Some("type"),
                super::bareword::simple_type_node(name),
            )],
        }));
    }
    trait_is(name)
}

/// The `traits` items for a declaration's rendered custom traits, in source
/// order.
// Cost: O(t), t = custom traits of the declaration.
pub(super) fn view_node(
    names: &NameScope,
    custom_traits: &[(String, Option<Expr>)],
) -> Result<Vec<Item>, ParseFailure> {
    let mut items = Vec::new();
    for (name, arg) in custom_traits {
        if !is_rendered(names, name, arg) {
            continue;
        }
        if let Some(phase) = crate::ast::routine_trait::will_phase(name) {
            let node = super::will_trait::will_node(names, phase, arg.as_ref())?;
            items.push(Item::rakuast(Box::new(node)));
            continue;
        }
        if let Some(role) = crate::ast::routine_trait::does_type(name) {
            let node = super::routine_traits::does_node(names, role)?;
            items.push(Item::rakuast(Box::new(node)));
            continue;
        }
        let Some(arg) = arg else {
            // `is NAME`: a type when it names one at parse time, else a trait
            // name.
            let field = if is_container_type(names, name) {
                node_field(Some("type"), type_node(names, name)?)
            } else {
                node_field(
                    Some("name"),
                    name_from_identifier(crate::ast::unescape_user_trait(name)),
                )
            };
            items.push(Item::rakuast(Box::new(RakuAstNode {
                origin: Default::default(),
                class: RakuAstClass::TraitIs,
                fields: vec![field],
            })));
            continue;
        };
        // A list `(a, b)` is the parser's `Grouped(ArrayLiteral)`, written
        // inside the argument's own parentheses.
        let argument = match arg {
            Expr::Grouped(inner) if matches!(**inner, Expr::ArrayLiteral(_)) => {
                super::attribute::paren_argument(names, inner)?
            }
            other => super::attribute::paren_argument(names, other)?,
        };
        items.push(Item::rakuast(Box::new(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::TraitIs,
            fields: vec![
                node_field(
                    Some("name"),
                    name_from_identifier(crate::ast::unescape_user_trait(name)),
                ),
                node_field(Some("argument"), argument),
            ],
        })));
    }
    Ok(items)
}

/// Put `items` into `decl` as its `traits` field, ahead of the initializer.
// Cost: O(f), f = fields of `decl`.
pub(super) fn insert(decl: &mut RakuAstNode, items: Vec<Item>) {
    if items.is_empty() {
        return;
    }
    let at = decl
        .fields
        .iter()
        .position(|f| f.name == Some("initializer"))
        .unwrap_or(decl.fields.len());
    decl.fields.insert(
        at,
        RakuAstField {
            name: Some("traits"),
            value: RakuAstFieldValue::List(items),
        },
    );
}

/// `is dynamic`, which the parser keeps as the declaration's `is_dynamic`
/// flag rather than as a `custom_traits` entry, with the argument a
/// `is dynamic(ARG)` wrote (`VarMarks::dynamic_argument`).
// Cost: O(a), a = size of the argument.
pub(super) fn dynamic_trait(
    names: &NameScope,
    argument: Option<&Expr>,
) -> Result<Item, ParseFailure> {
    let mut fields = vec![node_field(Some("name"), name_from_identifier(DYNAMIC))];
    if let Some(arg) = argument {
        fields.push(node_field(
            Some("argument"),
            super::attribute::paren_argument(names, arg)?,
        ));
    }
    Ok(Item::rakuast(Box::new(RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::TraitIs,
        fields,
    })))
}

/// A declaration's `traits` back as `custom_traits` entries, in order, and
/// the `is dynamic` among them: `None` without one, else its written argument.
// Cost: O(t + a), t = traits of the declaration, a = size of their arguments.
pub(super) fn lower(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<(CustomTraits, Option<Option<Expr>>), ParseFailure> {
    match lower_with_of(names, node)? {
        LoweredTraits {
            traits,
            dynamic,
            dynamic_pos: _,
            of_type: None,
        } => Ok((traits, dynamic)),
        _ => Err(super::lower::unsupported(node)),
    }
}

/// The declaration `node` without its `is` traits, and those as
/// `custom_traits` entries.
// Cost: O(t + a), t = traits of the declaration, a = size of their arguments.
pub(super) fn take_is_traits(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<(RakuAstNode, CustomTraits), ParseFailure> {
    let mut kept = node.clone();
    let mut taken = node.clone();
    let is_trait = |item: &Item| matches!(item.view(), ItemView::RakuAst(t) if t.class == RakuAstClass::TraitIs);
    for (part, wanted) in [(&mut kept, false), (&mut taken, true)] {
        part.fields.retain_mut(|field| match &mut field.value {
            RakuAstFieldValue::List(items) if field.name == Some("traits") => {
                items.retain(|item| is_trait(item) == wanted);
                !items.is_empty()
            }
            _ => !wanted,
        });
    }
    let (traits, _) = lower(names, &taken)?;
    Ok((kept, traits))
}

/// A variable declaration's lowered `traits` ([`lower_with_of`]).
pub(super) struct LoweredTraits {
    /// The `custom_traits` entries, in order.
    pub(super) traits: CustomTraits,
    /// The `is dynamic` among them: `None` without one, else its written argument.
    pub(super) dynamic: Option<Option<Expr>>,
    /// How many of `traits` came before the `is dynamic`.
    pub(super) dynamic_pos: usize,
    /// The type of a leading `Trait::Of` (`my @a of Int`).
    pub(super) of_type: Option<String>,
}

/// [`lower`] for a variable declaration, whose first trait may be the
/// `Trait::Of` of `my @a of Int`: its type comes back third.
// Cost: O(t + a), t = traits of the declaration, a = size of their arguments.
pub(super) fn lower_with_of(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<LoweredTraits, ParseFailure> {
    let refuse = || super::lower::unsupported(node);
    let Some(field) = node.fields.iter().find(|f| f.name == Some("traits")) else {
        return Ok(LoweredTraits {
            traits: Vec::new(),
            dynamic: None,
            dynamic_pos: 0,
            of_type: None,
        });
    };
    let RakuAstFieldValue::List(items) = &field.value else {
        return Err(refuse());
    };
    let mut traits = Vec::with_capacity(items.len());
    let mut dynamic = None;
    let mut dynamic_pos = 0;
    let mut of_type = None;
    for (index, item) in items.iter().enumerate() {
        let ItemView::RakuAst(t) = item.view() else {
            return Err(refuse());
        };
        if index == 0 && t.class == RakuAstClass::TraitOf {
            let type_node = super::lower::named_child_or_positional(t)?;
            if t.fields.len() != 1
                || !matches!(
                    type_node.class,
                    RakuAstClass::TypeSimple | RakuAstClass::TypeParameterized
                )
            {
                return Err(refuse());
            }
            of_type = Some(super::type_lower::type_constraint(names, t, type_node)?);
            continue;
        }
        // `will complain { … }` or one for a `trait_mod:<will>`;
        // `var_will::split` took the phasers.
        if t.class == RakuAstClass::TraitWill {
            traits.push(super::will_trait::lower_entry(names, t)?);
            continue;
        }
        if t.class != RakuAstClass::TraitIs {
            return Err(refuse());
        }
        // `is TYPE`: a container type.
        if let [field] = t.fields.as_slice()
            && field.name == Some("type")
        {
            let type_node = named_child(t, "type")?;
            if !matches!(
                type_node.class,
                RakuAstClass::TypeSimple | RakuAstClass::TypeParameterized
            ) {
                return Err(refuse());
            }
            let name = super::type_lower::type_constraint(names, t, type_node)?;
            traits.push((name, None));
            continue;
        }
        let name = match positional_leaf(named_child(t, "name")?)?.view() {
            ItemView::Str(s) => s.to_string(),
            _ => return Err(refuse()),
        };
        // A name that looks like a parser marker is a user trait here, kept
        // under its escape prefix.
        let name = crate::ast::escape_user_trait(&name).into_owned();
        if !is_custom_name(&name) && name != DEFAULT {
            return Err(refuse());
        }
        match t.fields.as_slice() {
            // `is dynamic` is the declaration's flag, not a custom trait.
            [_] if name == DYNAMIC => {
                dynamic_pos = traits.len();
                dynamic = Some(None);
            }
            [_, _] if name == DYNAMIC => {
                dynamic_pos = traits.len();
                let argument = named_child(t, "argument")?;
                dynamic = Some(Some(super::attribute::lower_paren_argument(
                    names, t, argument,
                )?));
            }
            // `is marked`.
            [_] => traits.push((name, None)),
            // `is default(EXPR)` / `is marked(ARGS)`.
            [_, _] => {
                let argument = named_child(t, "argument")?;
                let value = super::attribute::lower_paren_argument(names, t, argument)?;
                // A list `(a, b)` is the parser's grouped array literal.
                let value = match value {
                    Expr::ArrayLiteral(_) if name != DEFAULT => Expr::Grouped(Box::new(value)),
                    other => other,
                };
                traits.push((name, Some(value)));
            }
            _ => return Err(refuse()),
        }
    }
    Ok(LoweredTraits {
        traits,
        dynamic,
        dynamic_pos,
        of_type,
    })
}

/// Whether `name` is a class trait the view renders as a `Trait::Is` by
/// its name: a plain, user-level one, not one of the parser's internal marks.
// Cost: O(|name|).
pub(super) fn is_class_trait(name: &str) -> bool {
    is_custom_name(name)
}
