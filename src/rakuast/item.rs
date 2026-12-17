//! What a RakuAST node's field holds: a child node, a literal leaf, a pair
//! or a list of items. The syntax side's stand-in for the runtime `Value`
//! (ADR-21905 slice 7), so the tree can live in a crate that does not depend
//! on the interpreter.
//!
//! A child node is shared (`Arc`), as the runtime's `Value::RakuAst` is: the
//! in-place builders of the RakuAST model (`add-statement`, ...) write through
//! the node every holder sees, so a field and the value a user took from it
//! name the same node. A runtime object a user placed in a tree (a type
//! object's instance, a routine, a hash) is a host literal
//! ([`Literal::from_host`]) and keeps its identity. The host converts at the
//! object-model boundary (`value/rakuast_item_value.rs`).

use super::RakuAstNode;
use crate::ast::literal::{Literal, Repr};
use crate::ast::{HostValue, LitView};
use crate::symbol::Symbol;
use std::sync::Arc;

/// An item in a RakuAST node's field. See the module documentation.
#[derive(Debug, Clone)]
pub enum Item {
    /// A child node, shared with every holder.
    Node(Arc<RakuAstNode>),
    /// A leaf constant, or a host object.
    Lit(Literal),
    /// A pair: its key and its value.
    Pair(Arc<(Item, Item)>),
    /// A list of items.
    List(Arc<Vec<Item>>),
}

/// A borrowed view of an [`Item`], for matching on its kind.
#[derive(Debug, Clone, Copy)]
pub enum ItemView<'a> {
    RakuAst(&'a RakuAstNode),
    Pair(&'a Item, &'a Item),
    List(&'a [Item]),
    Nil,
    Bool(bool),
    Int(i64),
    Num(f64),
    Str(&'a str),
    Rat(i64, i64),
    Package(Symbol),
    /// Any other literal kind (a big integer, a version, a complex number).
    OtherLit(&'a Literal),
    /// A host object (see the module documentation).
    Host(&'a HostValue),
}

impl Item {
    pub const NIL: Item = Item::Lit(Literal(Repr::Nil));
    pub const TRUE: Item = Item::Lit(Literal(Repr::Bool(true)));
    pub const FALSE: Item = Item::Lit(Literal(Repr::Bool(false)));

    /// A child node.
    // Cost: O(1).
    #[inline]
    pub fn rakuast(node: Box<RakuAstNode>) -> Self {
        Item::Node(Arc::from(node))
    }

    /// A string leaf.
    // Cost: O(|s|).
    #[inline]
    pub fn str(s: String) -> Self {
        Item::Lit(Literal::str(s))
    }

    /// A string leaf.
    // Cost: O(|s|).
    #[inline]
    pub fn str_from(s: &str) -> Self {
        Item::Lit(Literal::str_from(s))
    }

    /// An integer leaf.
    // Cost: O(1).
    #[inline]
    pub fn int(n: i64) -> Self {
        Item::Lit(Literal::int(n))
    }

    /// A float leaf.
    // Cost: O(1).
    #[inline]
    pub fn num(f: f64) -> Self {
        Item::Lit(Literal::num(f))
    }

    /// A boolean leaf.
    // Cost: O(1).
    #[inline]
    pub fn truth(b: bool) -> Self {
        Item::Lit(Literal::truth(b))
    }

    /// A type object, by name.
    // Cost: O(1).
    #[inline]
    pub fn package(name: Symbol) -> Self {
        Item::Lit(Literal::package(name))
    }

    /// A list of items.
    // Cost: O(1).
    #[inline]
    pub fn array(items: Vec<Item>) -> Self {
        Item::List(Arc::new(items))
    }

    /// A pair with a string key.
    // Cost: O(|key|).
    #[inline]
    pub fn pair(key: String, value: Item) -> Self {
        Item::Pair(Arc::new((Item::str(key), value)))
    }

    /// A pair with any key.
    // Cost: O(1).
    #[inline]
    pub fn pair_of(key: Item, value: Item) -> Self {
        Item::Pair(Arc::new((key, value)))
    }

    /// A host object.
    // Cost: O(1).
    #[inline]
    pub fn host(value: HostValue) -> Self {
        Item::Lit(Literal::from_host(value))
    }

    /// The item's kind, borrowed.
    // Cost: O(1).
    pub fn view(&self) -> ItemView<'_> {
        match self {
            Item::Node(node) => ItemView::RakuAst(node),
            Item::Pair(pair) => ItemView::Pair(&pair.0, &pair.1),
            Item::List(items) => ItemView::List(items),
            Item::Lit(lit) => match &lit.0 {
                Repr::Host(host) => ItemView::Host(host),
                _ => match lit.view() {
                    LitView::Nil => ItemView::Nil,
                    LitView::Bool(b) => ItemView::Bool(b),
                    LitView::Int(n) => ItemView::Int(n),
                    LitView::Num(f) => ItemView::Num(f),
                    LitView::Str(s) => ItemView::Str(s),
                    LitView::Rat(n, d) => ItemView::Rat(n, d),
                    LitView::Package(name) => ItemView::Package(name),
                    _ => ItemView::OtherLit(lit),
                },
            },
        }
    }

    /// The child node, if the item is one.
    // Cost: O(1).
    #[inline]
    pub fn as_rakuast(&self) -> Option<&RakuAstNode> {
        match self {
            Item::Node(node) => Some(node),
            _ => None,
        }
    }

    /// The shared child node, if the item is one.
    // Cost: O(1).
    #[inline]
    pub fn node_arc(&self) -> Option<&Arc<RakuAstNode>> {
        match self {
            Item::Node(node) => Some(node),
            _ => None,
        }
    }

    /// The literal, if the item is a leaf.
    // Cost: O(1).
    #[inline]
    pub fn as_lit(&self) -> Option<&Literal> {
        match self {
            Item::Lit(lit) => Some(lit),
            _ => None,
        }
    }

    /// The text, if the item is a string (or a host string).
    // Cost: O(1).
    #[inline]
    pub fn as_str(&self) -> Option<&str> {
        match self {
            Item::Lit(lit) => lit.as_str(),
            _ => None,
        }
    }

    /// The integer, if the item is one that fits in 64 bits.
    // Cost: O(1).
    #[inline]
    pub fn as_int(&self) -> Option<i64> {
        match self {
            Item::Lit(lit) => lit.as_int(),
            _ => None,
        }
    }

    /// The items, if the item is a list.
    // Cost: O(1).
    #[inline]
    pub fn as_list(&self) -> Option<&[Item]> {
        match self {
            Item::List(items) => Some(items),
            _ => None,
        }
    }

    /// Whether the item is `Nil`.
    // Cost: O(1).
    #[inline]
    pub fn is_nil(&self) -> bool {
        match self {
            Item::Lit(lit) => lit.is_nil(),
            _ => false,
        }
    }

    /// The item's truthiness (`so`), as the runtime value it stands for
    /// answers it.
    // Cost: O(1), or the host object's truthiness.
    pub fn truthy(&self) -> bool {
        match self {
            Item::Node(_) | Item::Pair(_) => true,
            Item::List(items) => !items.is_empty(),
            Item::Lit(lit) => match &lit.0 {
                Repr::Nil | Repr::Package(_) => false,
                Repr::Bool(b) => *b,
                Repr::Int(n) => *n != 0,
                Repr::BigInt(n) => **n != num_bigint::BigInt::ZERO,
                Repr::Num(f) => *f != 0.0 || f.is_nan(),
                Repr::Str(s) => !s.is_empty(),
                Repr::Rat(n, _) => *n != 0,
                Repr::BigRat(n, _) => **n != num_bigint::BigInt::ZERO,
                Repr::Complex(re, im) => *re != 0.0 || *im != 0.0,
                Repr::EmptySet | Repr::EmptyArray | Repr::EmptySlip => false,
                Repr::Host(host) => host.object().truthy(),
                _ => true,
            },
        }
    }
}

impl From<Literal> for Item {
    #[inline]
    fn from(lit: Literal) -> Self {
        Item::Lit(lit)
    }
}

impl PartialEq for Item {
    /// Structural equality, as the runtime's value equality answers it for
    /// the kinds a tree holds: nodes by their fields, leaves by kind and
    /// value, host objects by the host's equality.
    // Cost: O(size of the smaller tree).
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Item::Node(a), Item::Node(b)) => Arc::ptr_eq(a, b) || **a == **b,
            (Item::Pair(a), Item::Pair(b)) => Arc::ptr_eq(a, b) || **a == **b,
            (Item::List(a), Item::List(b)) => Arc::ptr_eq(a, b) || **a == **b,
            (Item::Lit(a), Item::Lit(b)) => lit_eq(a, b),
            _ => false,
        }
    }
}

// Cost: O(1) for scalar kinds; O(text) for strings.
fn lit_eq(a: &Literal, b: &Literal) -> bool {
    match (&a.0, &b.0) {
        (Repr::Nil, Repr::Nil) | (Repr::Whatever, Repr::Whatever) => true,
        (Repr::Bool(x), Repr::Bool(y)) => x == y,
        (Repr::Int(x), Repr::Int(y)) => x == y,
        (Repr::BigInt(x), Repr::BigInt(y)) => x == y,
        (Repr::Num(x), Repr::Num(y)) => x == y,
        (Repr::Str(x), Repr::Str(y)) => x == y,
        (Repr::Rat(xn, xd), Repr::Rat(yn, yd)) => xn == yn && xd == yd,
        (Repr::BigRat(xn, xd), Repr::BigRat(yn, yd)) => xn == yn && xd == yd,
        (Repr::Complex(xr, xi), Repr::Complex(yr, yi)) => xr == yr && xi == yi,
        (Repr::Version(x), Repr::Version(y)) => x == y,
        (Repr::Package(x), Repr::Package(y)) => x == y,
        (Repr::Pair(xk, xv), Repr::Pair(yk, yv)) => xk == yk && lit_eq(xv, yv),
        (Repr::Uni(xf, xt), Repr::Uni(yf, yt)) => xf == yf && xt == yt,
        (Repr::EmptySet, Repr::EmptySet)
        | (Repr::EmptyArray, Repr::EmptyArray)
        | (Repr::EmptySlip, Repr::EmptySlip) => true,
        (Repr::Allomorph(xt, xn), Repr::Allomorph(yt, yn)) => xt == yt && lit_eq(xn, yn),
        (Repr::Host(x), Repr::Host(y)) => x.object().host_eq(y.object()),
        _ => false,
    }
}
