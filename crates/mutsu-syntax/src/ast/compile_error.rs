//! A compile-time error as data (ADR-21905 D4).
//!
//! The parser and the frontend describe the `X::*` exception a syntax error
//! raises by its class name and attributes; the interpreter turns that
//! description into the exception object where it turns a parse failure into a
//! Raku exception. The attributes are what source text and the parser can
//! know: literals, lists of them, and nested compile errors (an
//! `X::Comp::Group`'s panic, sorrows and worries).

use super::{HostValue, Literal};
use crate::symbol::Symbol;

/// One attribute value of a [`CompileError`].
#[derive(Debug, Clone)]
pub enum ErrAttr {
    /// A constant source text can spell (a string, a number, a type object).
    Lit(Literal),
    /// A positional list (`.sorrows`, `.suggestions`).
    List(Vec<ErrAttr>),
    /// A nested exception (`X::Comp::Group`'s `.panic` and its members).
    Error(Box<CompileError>),
    /// A hash, in insertion order (`X::Undeclared::Symbols`'s `.post_types`).
    Hash(Vec<(String, ErrAttr)>),
}

impl ErrAttr {
    /// A string.
    // Cost: O(1).
    #[inline]
    pub fn str(s: String) -> Self {
        ErrAttr::Lit(Literal::str(s))
    }

    /// A string from a borrowed one.
    // Cost: O(n), n = length of `s`.
    #[inline]
    pub fn str_from(s: &str) -> Self {
        ErrAttr::Lit(Literal::str_from(s))
    }

    /// An integer.
    // Cost: O(1).
    #[inline]
    pub fn int(n: i64) -> Self {
        ErrAttr::Lit(Literal::int(n))
    }

    /// A type object, by name.
    // Cost: O(1).
    #[inline]
    pub fn package(sym: Symbol) -> Self {
        ErrAttr::Lit(Literal::package(sym))
    }

    /// `True` or `False`.
    // Cost: O(1).
    #[inline]
    pub fn truth(b: bool) -> Self {
        ErrAttr::Lit(Literal::truth(b))
    }

    /// A list.
    // Cost: O(1).
    #[inline]
    pub fn array(items: Vec<ErrAttr>) -> Self {
        ErrAttr::List(items)
    }

    /// The string, if this attribute is a string literal.
    // Cost: O(1).
    pub fn as_str(&self) -> Option<&str> {
        match self {
            ErrAttr::Lit(lit) => lit.as_str(),
            _ => None,
        }
    }
}

impl From<CompileError> for ErrAttr {
    fn from(err: CompileError) -> Self {
        ErrAttr::Error(Box::new(err))
    }
}

impl From<Literal> for ErrAttr {
    fn from(lit: Literal) -> Self {
        ErrAttr::Lit(lit)
    }
}

/// The attributes of a [`CompileError`], in the order they were set. Setting
/// a name again replaces its value.
#[derive(Debug, Clone, Default)]
pub struct ErrAttrs(Vec<(Symbol, ErrAttr)>);

impl ErrAttrs {
    /// No attributes.
    // Cost: O(1).
    pub fn new() -> Self {
        ErrAttrs(Vec::new())
    }

    /// Set `name` to `value`.
    // Cost: O(n), n = attributes already set.
    pub fn insert(&mut self, name: impl AsRef<str>, value: ErrAttr) {
        let name = Symbol::intern(name.as_ref());
        match self.0.iter_mut().find(|(n, _)| *n == name) {
            Some(slot) => slot.1 = value,
            None => self.0.push((name, value)),
        }
    }

    /// Set `name` to `value` unless it is already set.
    // Cost: O(n), n = attributes already set.
    pub fn insert_if_absent(&mut self, name: &str, value: ErrAttr) {
        if self.get(name).is_none() {
            self.insert(name, value);
        }
    }

    /// The value of `name`, if set.
    // Cost: O(n), n = attributes set.
    pub fn get(&self, name: &str) -> Option<&ErrAttr> {
        self.0
            .iter()
            .find(|(n, _)| n.as_str() == name)
            .map(|(_, v)| v)
    }

    /// The attributes, in the order they were set.
    // Cost: O(1).
    pub fn iter(&self) -> impl Iterator<Item = (Symbol, &ErrAttr)> {
        self.0.iter().map(|(n, v)| (*n, v))
    }
}

impl<const N: usize> From<[(String, ErrAttr); N]> for ErrAttrs {
    fn from(pairs: [(String, ErrAttr); N]) -> Self {
        let mut attrs = ErrAttrs::new();
        for (name, value) in pairs {
            attrs.insert(name, value);
        }
        attrs
    }
}

/// An `X::*` exception described by its class and attributes. See the module
/// documentation.
#[derive(Debug, Clone)]
pub struct CompileError {
    /// The exception class (`X::Syntax::Malformed`).
    pub class: Symbol,
    pub attrs: ErrAttrs,
    /// The exception object itself, when the error came from code that built
    /// one (the frontend's lowering still reports a runtime error, until it
    /// moves with the parser, D5). `attrs` then holds a copy of its
    /// string and integer attributes for the parser's own checks, and the
    /// host's conversion hands back this object, keeping its identity.
    pub host: Option<HostValue>,
}

/// The attribute [`CompileError::ahead_of_end`] sets. The runtime, which knows
/// the source, replaces it by the position.
pub const BYTES_TO_END: &str = "bytes-to-end";

impl CompileError {
    /// An exception of `class` with `attrs`.
    // Cost: O(1).
    pub fn make_instance(class: Symbol, attrs: impl Into<ErrAttrs>) -> Self {
        CompileError {
            class,
            attrs: attrs.into(),
            host: None,
        }
    }

    /// An exception of the class named `class`, from `(name, value)` pairs.
    // Cost: O(n), n = number of attributes.
    pub fn make_exception(class: &str, attrs: &[(&str, ErrAttr)]) -> Self {
        let mut map = ErrAttrs::new();
        for (name, value) in attrs {
            map.insert(name, value.clone());
        }
        CompileError::make_instance(Symbol::intern(class), map)
    }

    /// An `X::Comp::Group` bundling a fatal `panic` with the `sorrows` and
    /// `worries` one construct drew, the way rakudo's compiler accumulates
    /// them.
    // Cost: O(n), n = number of complaints.
    pub fn make_comp_group(
        message: String,
        panic: Option<CompileError>,
        sorrows: Vec<CompileError>,
        worries: Vec<CompileError>,
    ) -> Self {
        let mut map = ErrAttrs::new();
        map.insert("message", ErrAttr::str(message));
        map.insert(
            "sorrows",
            ErrAttr::array(sorrows.into_iter().map(ErrAttr::from).collect()),
        );
        map.insert(
            "worries",
            ErrAttr::array(worries.into_iter().map(ErrAttr::from).collect()),
        );
        if let Some(panic) = panic {
            map.insert("panic", ErrAttr::from(panic));
        }
        CompileError::make_instance(Symbol::intern("X::Comp::Group"), map)
    }

    /// The class name.
    // Cost: O(1).
    pub fn class_name(&self) -> &'static str {
        self.class.as_str()
    }

    /// The error, a part of an `X::Comp::Group`, with the place it points at:
    /// `bytes` ahead of the end of the source.
    // Cost: O(n), n = attributes set.
    pub fn ahead_of_end(mut self, bytes: usize) -> Self {
        self.attrs.insert(BYTES_TO_END, ErrAttr::int(bytes as i64));
        self
    }

    /// The value of attribute `name`, if set.
    // Cost: O(n), n = attributes set.
    pub fn attr(&self, name: &str) -> Option<&ErrAttr> {
        self.attrs.get(name)
    }

    /// The string value of attribute `name`, if it is a string.
    // Cost: O(n), n = attributes set.
    pub fn attr_str(&self, name: &str) -> Option<&str> {
        self.attr(name)?.as_str()
    }
}
