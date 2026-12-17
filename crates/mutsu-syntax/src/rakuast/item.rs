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
    BigInt(&'a num_bigint::BigInt),
    BigRat(&'a num_bigint::BigInt, &'a num_bigint::BigInt),
    Complex(f64, f64),
    /// A version, as written after the `v`.
    Version(&'a str),
    /// A regex literal.
    Regex(&'a crate::ast::regex_lit::RegexLit),
    /// Any other literal kind (`∅`, an allomorph, a `Uni`).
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
        match ITEM_HOST.get() {
            Some(host) => (host.from_host)(&value),
            None => Item::Lit(Literal::from_host(value)),
        }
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
                Repr::BigInt(n) => ItemView::BigInt(n),
                Repr::BigRat(n, d) => ItemView::BigRat(n, d),
                Repr::Complex(re, im) => ItemView::Complex(*re, *im),
                Repr::Version(v) => ItemView::Version(v),
                Repr::Regex(r) => ItemView::Regex(r),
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

/// A hash's entries, key and value, in order.
pub type HashEntries = Vec<(String, Item)>;

/// What [`ItemHost::normalize_host`] answers: the normalized item, `None`
/// when nothing changes.
pub type NormalizedHost = Result<Option<Item>, crate::ast::parse_failure::ParseFailure>;

/// What the host answers about its objects in a tree, and the string form
/// of the literal kinds whose spelling the runtime owns (a float's, a
/// rational's). The host installs it before it builds or reads a tree.
pub struct ItemHost {
    /// The item's `Str`.
    pub to_string: fn(&Item) -> String,
    /// A host list's items (`as_list_items`), `None` for a non-list.
    pub list_items: fn(&HostValue) -> Option<Vec<Item>>,
    /// What a host container holds; the object itself for a non-container.
    pub deref: fn(&HostValue) -> Item,
    /// A host itemized list without its item container.
    pub deitemize: fn(&HostValue) -> Item,
    /// Value equivalence (`eqv`) of two items.
    pub eqv: fn(&Item, &Item) -> bool,
    /// The item's type name, as an error message shows it.
    pub type_name: fn(&Item) -> String,
    /// The item a host object is: a node, pair or list host value becomes
    /// that item, any other stays a host literal.
    pub from_host: fn(&HostValue) -> Item,
    /// A node, pair or list item as a host literal.
    pub to_literal: fn(&Item) -> Literal,
    /// An attribute of a host object (`$!from` of a `RakuAST::Origin`).
    pub attr: fn(&HostValue, &str) -> Option<Item>,
    /// Set an attribute of a host object; `false` for a non-object.
    pub set_attr: fn(&HostValue, &str, Item) -> bool,
    /// The class a host object is an instance of.
    pub class_name: fn(&HostValue) -> Option<Symbol>,
    /// A new instance of `class` with `attrs` set.
    pub make_instance: fn(Symbol, Vec<(String, Item)>) -> Item,
    /// A new hash holding `entries`.
    pub make_hash: fn(Vec<(String, Item)>) -> Item,
    /// A new `Map` (an immutable hash) holding `entries`.
    pub make_map: fn(Vec<(String, Item)>) -> Item,
    /// A host hash's entries, `None` for a non-hash.
    pub hash_entries: fn(&HostValue) -> Option<HashEntries>,
    /// The item's `.raku`.
    pub raku: fn(&Item) -> String,
    /// The item's name as a debug message shows it (`unbox_debug_name`).
    pub debug_name: fn(&Item) -> String,
    /// The object a host mixin wraps (`$node but Role`), `None` for any
    /// other host object.
    pub unmixed: fn(&HostValue) -> Option<Item>,
    /// Fill the pending `CompUnit` node `pending` with `full`'s fields, in
    /// place: every holder of the pending node sees the filled one.
    pub fill_compunit: fn(&Item, &Item) -> bool,
    /// Replace the node `held` shares with `node`, in place: every holder of
    /// it sees the new one.
    pub replace_node: fn(&Item, RakuAstNode) -> bool,
    /// The RakuAST node a host value is, seeing through `but` mixins.
    pub host_node: fn(&HostValue) -> Option<&RakuAstNode>,
    /// Whether a host value is a RakuAST node (a user subclass of a node
    /// class included).
    pub host_is_node: fn(&HostValue) -> bool,
    /// A host node value normalized for lowering (`subclass::normalize_for_lower`):
    /// a user subclass instance becomes its native base node; `None` when
    /// nothing changes.
    pub normalize_host: fn(&HostValue, usize) -> NormalizedHost,
    /// The RakuAST gist of a host node value (a node, a user subclass
    /// instance of one, a mixin over one, or a `config` pair holding one) at
    /// `indent`; `None` for any other host value.
    pub render_host: fn(&HostValue, usize) -> Option<String>,
}

/// [`ItemHost::render_host`]; `None` with no host.
// Cost: the host's rendering.
pub fn render_host(host: &HostValue, indent: usize) -> Option<String> {
    item_host().and_then(|h| (h.render_host)(host, indent))
}

/// [`ItemHost::normalize_host`]; unchanged with no host.
// Cost: O(n), n = nodes of the value's tree.
pub fn normalize_host(
    host: &HostValue,
    depth: usize,
) -> Result<Option<Item>, crate::ast::parse_failure::ParseFailure> {
    match item_host() {
        Some(h) => (h.normalize_host)(host, depth),
        None => Ok(None),
    }
}

/// [`ItemHost::host_is_node`]; `false` with no host.
// Cost: O(1) besides the host's check.
pub fn host_is_node(host: &HostValue) -> bool {
    item_host().is_some_and(|h| (h.host_is_node)(host))
}

/// The host's answers; `None` before the runtime installs them (a parse with
/// no runtime: the object-model questions then have no answer).
// Cost: O(1).
#[inline]
fn item_host() -> Option<&'static ItemHost> {
    ITEM_HOST.get().copied()
}

static ITEM_HOST: std::sync::OnceLock<&'static ItemHost> = std::sync::OnceLock::new();

/// Install the host's answers. The first install wins; there is one host.
// Cost: O(1).
pub fn install_item_host(host: &'static ItemHost) {
    let _ = ITEM_HOST.set(host);
}

impl Item {
    /// The item's `Str`, as the runtime value it stands for answers it.
    // Cost: O(1) for a string or an integer; the host's work otherwise.
    pub fn to_string_value(&self) -> String {
        match self {
            Item::Lit(lit) => match &lit.0 {
                Repr::Str(s) => return s.to_string(),
                Repr::Int(n) => return n.to_string(),
                Repr::Bool(b) => return if *b { "True" } else { "False" }.to_string(),
                _ => {}
            },
            Item::Node(_) | Item::Pair(_) | Item::List(_) => {}
        }
        match ITEM_HOST.get() {
            Some(host) => (host.to_string)(self),
            None => format!("{self:?}"),
        }
    }

    /// The items of a list (or a host list or array).
    // Cost: O(1) for a list; O(n) for a host list of n items.
    pub fn as_list_items(&self) -> Option<std::borrow::Cow<'_, [Item]>> {
        match self {
            Item::List(items) => Some(std::borrow::Cow::Borrowed(&items[..])),
            Item::Lit(Literal(Repr::Host(host))) => {
                (ITEM_HOST.get()?.list_items)(host).map(std::borrow::Cow::Owned)
            }
            _ => None,
        }
    }

    /// What a host container holds; the item itself otherwise.
    // Cost: O(1) besides the host's work.
    pub fn deref_container(&self) -> Item {
        match self {
            Item::Lit(Literal(Repr::Host(host))) if let Some(h) = ITEM_HOST.get() => {
                (h.deref)(host)
            }
            _ => self.clone(),
        }
    }

    /// A host itemized list without its item container; the item itself
    /// otherwise.
    // Cost: O(1) besides the host's work.
    pub fn deitemize_element(self) -> Item {
        match &self {
            Item::Lit(Literal(Repr::Host(host))) if let Some(h) = ITEM_HOST.get() => {
                (h.deitemize)(host)
            }
            _ => self,
        }
    }

    /// The item's type name, as an error message shows it (`Int`,
    /// `RakuAST::Block`).
    // Cost: O(1) besides the host's work.
    pub fn type_name(&self) -> String {
        match ITEM_HOST.get() {
            Some(host) => (host.type_name)(self),
            None => match self {
                Item::Node(node) => format!("{:?}", node.class),
                Item::Pair(_) => "Pair".to_string(),
                Item::List(_) => "List".to_string(),
                Item::Lit(_) => "Any".to_string(),
            },
        }
    }

    /// The RakuAST node the item is or a host value wraps (a node with a role
    /// mixed in with `but`).
    // Cost: O(d), d = depth of nested mixins.
    pub fn node_of(&self) -> Option<&RakuAstNode> {
        match self {
            Item::Node(node) => Some(node),
            Item::Lit(lit) => (item_host()?.host_node)(lit.host()?),
            _ => None,
        }
    }

    /// The host object the item is, if it is one.
    // Cost: O(1).
    #[inline]
    pub fn as_host(&self) -> Option<&HostValue> {
        match self {
            Item::Lit(Literal(Repr::Host(host))) => Some(host),
            _ => None,
        }
    }

    /// An attribute of the host object the item is (`from` of a
    /// `RakuAST::Origin`); `None` for anything else.
    // Cost: O(1) besides the host's lookup.
    pub fn attr(&self, name: &str) -> Option<Item> {
        (item_host()?.attr)(self.as_host()?, name)
    }

    /// An integer attribute of the host object the item is.
    // Cost: O(1) besides the host's lookup.
    pub fn attr_int(&self, name: &str) -> Option<i64> {
        self.attr(name)?.as_int()
    }

    /// Set an attribute of the host object the item is; `false` when it is
    /// not one.
    // Cost: O(1) besides the host's store.
    pub fn set_attr(&self, name: &str, value: Item) -> bool {
        match (item_host(), self.as_host()) {
            (Some(h), Some(host)) => (h.set_attr)(host, name, value),
            _ => false,
        }
    }

    /// The class of the host object the item is.
    // Cost: O(1) besides the host's answer.
    pub fn class_name(&self) -> Option<Symbol> {
        (item_host()?.class_name)(self.as_host()?)
    }

    /// A new host object: an instance of `class` with `attrs` set. `None`
    /// with no host installed.
    // Cost: O(a), a = attributes, besides the host's work.
    pub fn make_instance(class: Symbol, attrs: Vec<(String, Item)>) -> Option<Item> {
        Some((item_host()?.make_instance)(class, attrs))
    }

    /// A new host hash holding `entries`; `None` with no host installed.
    // Cost: O(e), e = entries, besides the host's work.
    pub fn make_hash(entries: Vec<(String, Item)>) -> Option<Item> {
        Some((item_host()?.make_hash)(entries))
    }

    /// A new host `Map` holding `entries`; `None` with no host installed.
    // Cost: O(e), e = entries, besides the host's work.
    pub fn make_map(entries: Vec<(String, Item)>) -> Option<Item> {
        Some((item_host()?.make_map)(entries))
    }

    /// The entries of the host hash the item is.
    // Cost: O(e), e = entries.
    pub fn hash_entries(&self) -> Option<Vec<(String, Item)>> {
        (item_host()?.hash_entries)(self.as_host()?)
    }

    /// The object the host mixin the item is wraps.
    // Cost: O(1) besides the host's work.
    pub fn unmixed(&self) -> Option<Item> {
        (item_host()?.unmixed)(self.as_host()?)
    }

    /// Fill the pending `CompUnit` node this item is with `full`, in place
    /// (see [`ItemHost::fill_compunit`]); `false` when it cannot be.
    // Cost: O(f), f = fields of `full`.
    pub fn fill_compunit(&self, full: &Item) -> bool {
        item_host().is_some_and(|h| (h.fill_compunit)(self, full))
    }

    /// The item's `.raku`.
    // Cost: the host's rendering.
    pub fn raku(&self) -> String {
        match item_host() {
            Some(host) => (host.raku)(self),
            None => self.to_string_value(),
        }
    }

    /// The item's name as a debug message shows it.
    // Cost: the host's rendering.
    pub fn debug_name(&self) -> String {
        match item_host() {
            Some(host) => (host.debug_name)(self),
            None => self.to_string_value(),
        }
    }

    /// Replace the node this item shares with `node`, in place, so every
    /// holder sees it; `false` for a non-node or with no host.
    // Cost: O(1) besides dropping the old node.
    pub fn replace_node(&self, node: RakuAstNode) -> bool {
        item_host().is_some_and(|host| (host.replace_node)(self, node))
    }

    /// Value equivalence (`eqv`).
    // Cost: the host's equivalence check; O(size) structurally without one.
    pub fn eqv(&self, other: &Item) -> bool {
        match ITEM_HOST.get() {
            Some(host) => (host.eqv)(self, other),
            None => self == other,
        }
    }
}

impl From<Item> for Literal {
    /// The literal a leaf item is; a node, a pair or a list is the host's
    /// object for it.
    // Cost: O(1) for a leaf; the host's conversion otherwise.
    fn from(item: Item) -> Self {
        match item {
            Item::Lit(lit) => lit,
            other => match ITEM_HOST.get() {
                Some(host) => (host.to_literal)(&other),
                None => Literal(Repr::Nil),
            },
        }
    }
}

impl From<&Item> for Literal {
    #[inline]
    fn from(item: &Item) -> Self {
        Literal::from(item.clone())
    }
}

impl From<Literal> for Item {
    /// The item a literal is. A host literal holding a node, a pair or a
    /// list becomes that item, so a tree holds one form of each.
    #[inline]
    fn from(lit: Literal) -> Self {
        match lit.0 {
            Repr::Host(host) => Item::host(host),
            _ => Item::Lit(lit),
        }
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
