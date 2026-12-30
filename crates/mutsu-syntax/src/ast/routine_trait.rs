//! Written routine traits, before the parser folds them into execution fields.

use super::parsed::ParsedStmt;
use super::{Expr, Stmt};

#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
pub enum RoutineTrait {
    Is {
        name: String,
        argument: Option<TraitArgument>,
    },
    Returns(String),
    Of(String),
    /// `handles TERM` on a method, with the term as written (`<a b>`, `*`).
    Handles(Expr),
    /// `will PHASE BLOCK`, with the block as the closure the parser read.
    Will {
        phase: String,
        block: Expr,
    },
    /// `is TYPE`, `does ROLE` or `hides TYPE` on a class, role or grammar
    /// header: the type as written, bracketed arguments included
    /// (`R[Int]`), and the argument expressions the parser read from them.
    Parent {
        kind: ParentKind,
        name: String,
        args: Option<Vec<Expr>>,
    },
    /// `also TRAIT;`: a trait written as a statement of a package body. The
    /// parser applies it as a header trait; it is no part of the header.
    Also(Box<RoutineTrait>),
    /// The place in a routine's body of one `also` statement with these
    /// traits, in a record of its own; the record that opens the body holds
    /// each of them as an `Also`.
    AlsoStatement(Vec<RoutineTrait>),
    /// No trait: a statement label of the list it stands in, with its `Label`
    /// object, in a record of its own (`ast::scope_labels`).
    Label(String, super::HostValue),
    /// No trait: the return type of a block that is compiled in line, in a
    /// record of its own (`ast::block_return`).
    BlockReturns(String),
    Unsupported(String),
}

/// Which keyword a [`RoutineTrait::Parent`] was written with.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
pub enum ParentKind {
    Is,
    Does,
    Hides,
}

#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
pub enum TraitArgument {
    Parentheses(Expr),
    Words(String),
    ExportTags(Vec<String>),
    Operator(String),
}

/// The `custom_traits` entry of `is implementation-detail`, read back with
/// `Code.is-implementation-detail`.
pub const IMPLEMENTATION_DETAIL: &str = "implementation-detail";
/// The `custom_traits` entries of `is pure` and `is nodal`. Neither changes how
/// the routine runs; the object answers `.is-pure` / `.nodal` (#23411). Like
/// every `__` entry they are no trait of the user's.
pub const PURE_MARK: &str = "__is_pure";
pub const NODAL_MARK: &str = "__is_nodal";

/// A compiled BEGIN between two routine trait applications. The space
/// keeps this registration step outside the syntax of an `is` name.
pub const BEGIN_EFFECT: &str = "__begin effect";

/// Internal expression holding a constant initializer and its ordered traits.
pub const CONSTANT_TRAITS: &str = "__constant traits";

/// Keep the trait applications with the initializer so the BEGIN prologue
/// lifts both together. The compiler leaves the original value on the stack.
// Cost: O(t + n), t = traits, n = length of the declared name.
pub(crate) fn lower_constant_traits(stmt: &mut Stmt) {
    use super::{ConstantSigil, Literal};
    let Stmt::VarDecl {
        name,
        expr,
        custom_traits,
        constant: Some(sigil),
        ..
    } = stmt
    else {
        return;
    };
    if custom_traits.is_empty() {
        return;
    }
    let symbol = if *sigil == ConstantSigil::Scalar {
        format!("${name}")
    } else {
        name.clone()
    };
    let mut args = vec![
        std::mem::replace(expr, Expr::Literal(Literal::NIL)),
        Expr::Literal(Literal::str(symbol)),
    ];
    for (key, arg) in std::mem::take(custom_traits) {
        args.push(Expr::Literal(Literal::str(
            super::unescape_user_trait(&key).to_string(),
        )));
        args.push(arg.unwrap_or(Expr::Literal(Literal::TRUE)));
    }
    *expr = Expr::Call {
        name: crate::symbol::Symbol::intern(CONSTANT_TRAITS),
        args,
        listop: false,
    };
}

/// The entry the parser keeps for the core trait `name`, if it keeps one.
// Cost: O(1).
pub fn core_mark(name: &str) -> Option<&'static str> {
    match name {
        "pure" => Some(PURE_MARK),
        "nodal" => Some(NODAL_MARK),
        _ => None,
    }
}

/// Whether a `custom_traits` entry is one of [`core_mark`]'s.
// Cost: O(1).
pub fn is_core_mark(entry: &str) -> bool {
    matches!(entry, PURE_MARK | NODAL_MARK)
}

/// Whether the registration that runs ahead of a declaration keeps the
/// `custom_traits` entry `entry`: marks and built-in traits. A trait with a
/// user's handler waits for the declaration itself, as the handler or a type
/// it names may not exist before.
// Cost: O(1).
pub fn is_kept_ahead(entry: &str) -> bool {
    entry.starts_with("__")
        || entry.starts_with("DEPRECATED")
        || matches!(entry, "default" | IMPLEMENTATION_DETAIL)
}

/// Whether a `custom_traits` entry is an internal mark that no source spelling
/// stands for, unlike [`core_mark`]'s.
// Cost: O(1).
pub fn is_unspelled_mark(entry: &str) -> bool {
    entry.starts_with("__") && !is_core_mark(entry)
}

/// What marks a routine's `custom_traits` entry as a `will` trait: the entry of
/// `will prefix { … }` is `("will prefix", BLOCK)`. No `is` trait's name holds
/// a space.
const WILL_MARK: &str = "will ";

/// The `custom_traits` entry of `will PHASE BLOCK`.
// Cost: O(|phase|).
pub fn will_entry(phase: &str, block: Expr) -> (String, Option<Expr>) {
    (format!("{WILL_MARK}{phase}"), Some(block))
}

/// The phase of a `custom_traits` entry named `name` when it is a `will` trait.
// Cost: O(1).
pub fn will_phase(name: &str) -> Option<&str> {
    name.strip_prefix(WILL_MARK)
}

/// What marks a `custom_traits` entry as a `does` trait: the entry of `does
/// Role` is named `does Role`, and its argument is the role's expression.
const DOES_MARK: &str = "does ";

/// The `custom_traits` entry of `does TYPE` on a routine, a parameter or a
/// variable, whose `trait_mod:<does>` the program declares itself.
// Cost: O(|name|).
pub fn does_entry(name: &str, role: Expr) -> (String, Option<Expr>) {
    (does_name(name), Some(role))
}

/// The name of [`does_entry`]'s entry.
// Cost: O(|name|).
pub fn does_name(name: &str) -> String {
    format!("{DOES_MARK}{name}")
}

/// The type a `custom_traits` entry named `name` applies when it is a `does`
/// trait.
// Cost: O(1).
pub fn does_type(name: &str) -> Option<&str> {
    name.strip_prefix(DOES_MARK)
}

/// Add a trait the parser has just read to the record being built.
// Cost: O(1) plus building the trait.
pub fn note(written: &mut Vec<RoutineTrait>, make: impl FnOnce() -> RoutineTrait) {
    written.push(make());
}

/// The header's two execution lists (parents and custom traits) lose
/// their relative order. Keep the merge positions before dropping the
/// source record. A bare lower-case `is` is also a potential parent.
// Cost: O(t), t = written traits.
pub(crate) fn type_trait_positions(
    body: &[Stmt],
    parents: &[String],
    custom: &[(String, Option<Expr>)],
) -> Vec<usize> {
    if parents.is_empty() || custom.is_empty() {
        return Vec::new();
    }
    let mut count = 0;
    let mut positions = Vec::new();
    let mut entries = custom
        .iter()
        .filter(|(name, _)| !name.starts_with("__"))
        .peekable();
    for item in get(body).unwrap_or_default() {
        match item {
            RoutineTrait::Parent { .. } => count += 1,
            RoutineTrait::Is { name, argument } => {
                if argument.is_none() && parents.get(count) == Some(name) {
                    count += 1;
                } else if entries.next_if(|(key, _)| key == name).is_some() {
                    positions.push(count);
                }
            }
            _ => {}
        }
    }
    positions
}

/// The record is compiler-inert: only the RakuAST conversion reads it.
// Cost: O(n), n = statements in the body (moving the existing statements).
pub fn attach(body: &mut Vec<Stmt>, traits: Vec<RoutineTrait>) {
    retain(body, traits);
}

/// [`attach`] for the RakuAST lowering, which keeps the record whichever way
/// the lowered tree was parsed.
// Cost: O(n), n = statements in the body.
pub fn retain(body: &mut Vec<Stmt>, traits: Vec<RoutineTrait>) {
    if !traits.is_empty() {
        body.insert(0, Stmt::Ast(Box::new(ParsedStmt::RoutineTraits(traits))));
    }
}

/// Whether `record` is not the one that opens a body: the place of an `also`
/// statement, a label, or a block's return type.
// Cost: O(1).
fn stands_alone(record: &[RoutineTrait]) -> bool {
    matches!(
        record,
        [
            RoutineTrait::AlsoStatement(_)
                | RoutineTrait::Label(..)
                | RoutineTrait::BlockReturns(_)
        ]
    )
}

/// Add `traits` to the record that opens `body`, which may have none yet. A
/// record that stands alone is not it.
// Cost: O(n + t), n = statements in the body, t = traits.
pub fn append(body: &mut Vec<Stmt>, traits: Vec<RoutineTrait>) {
    let record = body.iter_mut().find_map(|stmt| match stmt {
        Stmt::Ast(node) => match node.as_mut() {
            ParsedStmt::RoutineTraits(record) if !stands_alone(record) => Some(record),
            _ => None,
        },
        _ => None,
    });
    match record {
        Some(record) => record.extend(traits),
        None => attach(body, traits),
    }
}

/// The `also TRAIT;` statements of a package body, in source order.
// Cost: O(n) to find the record, n = statements in the body.
pub fn also(body: &[Stmt]) -> impl Iterator<Item = &RoutineTrait> {
    get(body)
        .unwrap_or_default()
        .iter()
        .filter_map(|item| match item {
            RoutineTrait::Also(item) => Some(&**item),
            _ => None,
        })
}

/// What marks the place of an `also` statement with `traits` in a routine's
/// body: as inert as the record that opens it.
// Cost: O(1).
pub fn also_place(traits: Vec<RoutineTrait>) -> Stmt {
    let record = vec![RoutineTrait::AlsoStatement(traits)];
    Stmt::Ast(Box::new(ParsedStmt::RoutineTraits(record)))
}

/// What marks the place of `also is NAME`, the trait `item`, in the body of a
/// type: the registration of the type runs the trait there.
// Cost: O(1).
pub fn type_also_place(item: RoutineTrait) -> Stmt {
    also_place(vec![RoutineTrait::Also(Box::new(item))])
}

/// The trait whose place in the body of a type `stmt` marks.
// Cost: O(1).
pub fn type_also_at(stmt: &Stmt) -> Option<&RoutineTrait> {
    match also_at(stmt)? {
        [RoutineTrait::Also(item)] => Some(item),
        _ => None,
    }
}

/// The parser prepends bare `also is` parents to the role body after the
/// header parents. Put each back at its statement for the declaration walk.
/// Match from the end so a repeated name keeps its header occurrence.
// Cost: O(b * a), b = body statements, a = bare also clauses.
pub(crate) fn place_role_parents(body: &mut Vec<Stmt>) {
    let Some(first) = body.iter().position(|s| type_also_at(s).is_some()) else {
        return;
    };
    for i in (first..body.len()).rev() {
        let Some(RoutineTrait::Parent {
            kind: ParentKind::Is,
            name,
            ..
        }) = type_also_at(&body[i])
        else {
            continue;
        };
        if let Some(pos) = body[..first].iter().rposition(|stmt| {
            matches!(stmt, Stmt::DoesDecl { name: n, from_is: true, .. } if n.as_str() == name)
        }) {
            body.swap(pos, i);
        }
    }
    body.retain(|s| !matches!(type_also_at(s), Some(RoutineTrait::Parent { .. })));
}

/// The traits of the `also` statement whose place `stmt` marks.
// Cost: O(1).
pub fn also_at(stmt: &Stmt) -> Option<&[RoutineTrait]> {
    let Stmt::Ast(node) = stmt else {
        return None;
    };
    match node.as_ref() {
        ParsedStmt::RoutineTraits(record) => match record.as_slice() {
            [RoutineTrait::AlsoStatement(traits)] => Some(traits),
            _ => None,
        },
        _ => None,
    }
}

/// Whether the record `traits` has `is NAME`, in the header or as an `also`.
// Cost: O(t), t = traits.
pub fn applies(traits: &[RoutineTrait], wanted: &str) -> bool {
    traits.iter().any(|item| match item {
        RoutineTrait::Is { name, .. } => name == wanted,
        RoutineTrait::Also(item) => applies(std::slice::from_ref(&**item), wanted),
        _ => false,
    })
}

/// Whether a routine's return type was written as a `returns` / `of` trait
/// rather than a `-->` arrow: an undeclared one is `X::InvalidType`, while an
/// undeclared `-->` type is `X::Undeclared`.
// Cost: O(n), n = statements in the body.
pub fn return_type_is_trait(body: &[Stmt]) -> bool {
    get(body).is_some_and(|traits| {
        traits
            .iter()
            .any(|item| matches!(item, RoutineTrait::Returns(_) | RoutineTrait::Of(_)))
    })
}

// Cost: O(n), n = statements in the body.
pub fn get(body: &[Stmt]) -> Option<&[RoutineTrait]> {
    body.iter().find_map(|stmt| match stmt {
        Stmt::Ast(node) => match node.as_ref() {
            ParsedStmt::RoutineTraits(traits) if !stands_alone(traits) => Some(traits.as_slice()),
            _ => None,
        },
        _ => None,
    })
}

/// The statement `also is A is B;` until its body splits it into one `also` for
/// each trait.
// Cost: O(1).
pub(crate) fn also_group(traits: Vec<super::Stmt>) -> super::Stmt {
    super::Stmt::SyntheticBlock(traits)
}
