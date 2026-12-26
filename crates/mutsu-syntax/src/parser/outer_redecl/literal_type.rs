//! A number written where a variable of another numeric type takes it:
//! `my Int $x = 4.5` and `my Num $x; $x = 4` are
//! `X::Syntax::Number::LiteralType` at compile time, and so is any number for
//! a variable of an enum or of a class with a numeric parent.
//!
//! Only the literal itself is judged: `-4.5`, `(4.5)` and `1/2` are
//! expressions, whose value is checked when it is stored.

use super::numeric_lineage::{NumericKind, core_numeric_kind};
use super::{Ctx, ScopeDiagnostic};
use crate::ast::lit_view::LitView;
use crate::ast::{Expr, Literal, Stmt};
use crate::raku_text::format_num_raku;
use crate::symbol::Symbol;

/// The numeric types a variable's declaration is judged for.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum NumericType {
    Int,
    Num,
    Rat,
    FatRat,
    Complex,
    Bool,
    NativeInt,
    NativeNum,
    /// Any other numeric type, by the name messages give it.
    Declared(NumericKind, Symbol),
}

impl NumericType {
    /// The core type `constraint` names; `None` for anything but a plain
    /// numeric type (a smiley, a coercion, a class of the program).
    // Cost: O(1).
    fn named(constraint: &str) -> Option<Self> {
        Some(match constraint {
            "Int" => NumericType::Int,
            "Num" => NumericType::Num,
            "Rat" => NumericType::Rat,
            "FatRat" => NumericType::FatRat,
            "Complex" => NumericType::Complex,
            "Bool" => NumericType::Bool,
            "num" | "num32" | "num64" => NumericType::NativeNum,
            "int" | "int8" | "int16" | "int32" | "int64" | "uint" | "uint8" | "uint16"
            | "uint32" | "uint64" | "byte" | "atomicint" => NumericType::NativeInt,
            name => NumericType::Declared(core_numeric_kind(name)?, Symbol::intern(name)),
        })
    }

    /// The name the message gives it.
    // Cost: O(1).
    pub(super) fn name(self) -> &'static str {
        match self {
            NumericType::Declared(_, name) => name.as_str(),
            NumericType::Int => "Int",
            NumericType::Num => "Num",
            NumericType::Rat => "Rat",
            NumericType::FatRat => "FatRat",
            NumericType::Complex => "Complex",
            NumericType::Bool => "Bool",
            NumericType::NativeInt => "int",
            NumericType::NativeNum => "num",
        }
    }

    /// The method that converts a value to it.
    fn conversion(self) -> &'static str {
        match self {
            NumericType::NativeInt => "Int",
            NumericType::NativeNum => "Num",
            boxed => boxed.name(),
        }
    }

    /// The kind of native storage, as `nqp::objprimspec` numbers it; 0 for
    /// an object.
    fn native(self) -> i64 {
        match self {
            NumericType::NativeInt => 1,
            NumericType::NativeNum => 2,
            _ => 0,
        }
    }
}

/// A number written as a literal.
#[derive(Debug, Clone, Copy, PartialEq)]
enum Number {
    Int(i64),
    Num(f64),
    Rat(i64, i64),
    Complex(f64, f64),
}

impl Number {
    /// The number `expr` is written as. An `Inf` or `pi` is a term, and a
    /// negative number an expression the parser folded.
    // Cost: O(1).
    fn written(expr: &Expr) -> Option<(Self, &Literal)> {
        let expr = match expr {
            Expr::Spelled(spelled) => &spelled.expr,
            expr => expr,
        };
        let Expr::Literal(literal) = expr else {
            return None;
        };
        use std::f64::consts::{E, PI, TAU};
        let number = match literal.view() {
            LitView::Int(n) if n >= 0 => Number::Int(n),
            LitView::Num(n)
                if n.is_finite() && n.is_sign_positive() && ![E, PI, TAU].contains(&n) =>
            {
                Number::Num(n)
            }
            LitView::Rat(n, d) if n >= 0 && d > 0 => Number::Rat(n, d),
            // `3i` is an expression too, and reads like `<0+3i>`.
            LitView::Complex(re, im) if re != 0.0 && re.is_finite() && im.is_finite() => {
                Number::Complex(re, im)
            }
            _ => return None,
        };
        Some((number, literal))
    }

    /// Whether a variable of type `wanted` takes it as it is.
    fn fits(self, wanted: NumericType) -> bool {
        match self {
            _ if let NumericType::Declared(NumericKind::Role(_), name) = wanted => {
                match name.as_str() {
                    "Numeric" => true,
                    "Real" => !matches!(self, Number::Complex(..)),
                    "Rational" => matches!(self, Number::Rat(..)),
                    _ => false,
                }
            }
            Number::Int(_) => matches!(wanted, NumericType::Int | NumericType::NativeInt),
            Number::Num(_) => matches!(wanted, NumericType::Num | NumericType::NativeNum),
            Number::Rat(..) => wanted == NumericType::Rat,
            Number::Complex(..) => wanted == NumericType::Complex,
        }
    }

    fn type_name(self) -> &'static str {
        match self {
            Number::Int(_) => "Int",
            Number::Num(_) => "Num",
            Number::Rat(..) => "Rat",
            Number::Complex(..) => "Complex",
        }
    }

    fn value(self) -> f64 {
        match self {
            Number::Int(n) => n as f64,
            Number::Num(n) => n,
            Number::Rat(n, d) => n as f64 / d as f64,
            Number::Complex(re, _) => re,
        }
    }

    /// Its `.raku`.
    fn raku(self) -> String {
        match self {
            Number::Int(n) => n.to_string(),
            Number::Num(n) => format_num_raku(n),
            Number::Rat(n, d) => rat_raku(n, d),
            Number::Complex(re, im) => format!("<{re}{im:+}i>"),
        }
    }

    /// How the value is written as one of type `wanted`, where that is short.
    fn respelled(self, wanted: NumericType) -> Option<String> {
        if matches!(self, Number::Complex(_, im) if im != 0.0) {
            return None;
        }
        let value = self.value();
        Some(match wanted {
            NumericType::Int | NumericType::NativeInt => match self {
                Number::Rat(n, d) => (n / d).to_string(),
                _ if value < 1e15 => format!("{}", value.trunc()),
                _ => return None,
            },
            NumericType::Num => format_num_raku(value),
            NumericType::NativeNum => return None,
            NumericType::Rat if value.fract() == 0.0 && value < 1e15 => format!("{value}.0"),
            NumericType::Rat => return None,
            NumericType::FatRat => match self {
                Number::Rat(n, d) => format!("FatRat.new({n}, {d})"),
                _ if value.fract() == 0.0 && value < 1e15 => format!("FatRat.new({value}, 1)"),
                _ => return None,
            },
            NumericType::Complex => format!("<{value}+0i>"),
            NumericType::Bool if value == 0.0 => "Bool::False".to_string(),
            NumericType::Bool => "Bool::True".to_string(),
            // `.Order` is the one conversion of this sort that numbers have.
            NumericType::Declared(_, name) if name.as_str() == "Order" => match value >= 1.0 {
                true => "Order::More".to_string(),
                false => "Order::Same".to_string(),
            },
            NumericType::Declared(..) => return None,
        })
    }

    /// The type that takes both it and values of type `wanted`.
    fn common_type(self, wanted: NumericType) -> &'static str {
        match (wanted, self) {
            (NumericType::Declared(kind, name), _) => {
                kind.common_type(name.as_str(), self.type_name())
            }
            (NumericType::Bool, Number::Complex(..)) => "Cool",
            (NumericType::Complex, _) | (_, Number::Complex(..)) => "Numeric",
            (NumericType::FatRat, Number::Rat(..)) => "Rational",
            (NumericType::Bool, Number::Int(_)) => "Int",
            (NumericType::Bool, _) => "Cool",
            _ => "Real",
        }
    }
}

/// The `.raku` of a number written as `literal`.
// Cost: O(log n), n = the number.
pub(super) fn written_raku(literal: &Literal) -> Option<String> {
    let expr = Expr::Literal(literal.clone());
    Number::written(&expr).map(|(number, _)| number.raku())
}

/// The type of the number `expr` is written as.
// Cost: O(1).
pub(super) fn written_type(expr: &Expr) -> Option<&'static str> {
    Number::written(expr).map(|(number, _)| number.type_name())
}

/// The `.raku` of a non-negative `Rat`: a decimal when it has one.
// Cost: O(log d).
fn rat_raku(n: i64, d: i64) -> String {
    let mut rest = d;
    for prime in [2, 5] {
        while rest % prime == 0 {
            rest /= prime;
        }
    }
    if rest != 1 {
        return format!("<{n}/{d}>");
    }
    let decimal = (n as f64 / d as f64).to_string();
    match decimal.contains('.') {
        true => decimal,
        false => format!("{decimal}.0"),
    }
}

/// A literal of the wrong type, ready to be reported.
#[derive(Debug, Clone)]
pub struct MistypedLiteral {
    /// The variable as declared, `$x`.
    pub varname: String,
    /// The type, the boxed one for a native.
    pub vartype: String,
    pub native: i64,
    pub suggestiontype: String,
    pub value: crate::ast::Literal,
    pub message: String,
    pub line: i64,
    /// Where the variable stands in the unit.
    pub at: Option<u32>,
}

impl Ctx {
    /// The numeric type `name` stands for here, where the program may have
    /// declared a type, a constant or a type capture of that name.
    // Cost: O(d + p), d = lexical scope depth, p = nesting of the package.
    pub(super) fn numeric_type(&self, name: &str) -> Option<NumericType> {
        let key = format!("\\{name}");
        let declaring = self
            .scopes
            .iter()
            .rev()
            .find(|scope| scope.rebinds.contains_key(&key));
        match declaring {
            // A type capture, a constant, or a type parameter.
            Some(scope) if !scope.types.contains_key(name) => return None,
            Some(_) => {}
            None => {
                if let Some(core) = NumericType::named(name) {
                    let imported = matches!(core, NumericType::Declared(..))
                        && crate::parser::stmt::simple::is_user_declared_type(name);
                    return (!imported).then_some(core);
                }
            }
        }
        let (declared, full_name) = self.visible_type(name)?;
        let (kind, own_name) = declared.numeric()?;
        let shown = match kind {
            NumericKind::Enum(_) => own_name,
            _ => Symbol::intern(&full_name),
        };
        Some(NumericType::Declared(kind, shown))
    }

    /// Whether the program declares a type, a constant or a type capture
    /// `name` in a scope around this place.
    // Cost: O(d), d = lexical scope depth.
    pub(super) fn is_redeclared_term(&self, name: &str) -> bool {
        let key = format!("\\{name}");
        self.scopes.iter().any(|s| s.rebinds.contains_key(&key))
    }

    /// Judges the literal `expr` stored in the variable `varname`, whose
    /// declared type is `wanted` with the type smiley `smiley` (`:D`, `:U` or
    /// none).
    // Cost: O(1).
    fn check_literal(&mut self, varname: &str, wanted: NumericType, smiley: &str, expr: &Expr) {
        let Some((number, literal)) = Number::written(expr) else {
            return;
        };
        if self.found.is_some() || number.fits(wanted) {
            return;
        }
        let value = number.raku();
        let conversion = format!("{}{smiley}", wanted.conversion());
        // Rakudo looks for a common type and another spelling by the exact
        // type, which one with a smiley never is.
        let exact = smiley.is_empty();
        let suggestiontype = match exact {
            true => number.common_type(wanted).to_string(),
            false => conversion.clone(),
        };
        let mut message = format!(
            "Cannot assign a literal of type {} ({value}) to a {}variable ({varname}) of type {}{smiley}. \
             You can declare the variable to be of type {suggestiontype}, or try to coerce the \
             value with {value}.{conversion} or {conversion}({value})",
            number.type_name(),
            if wanted.native() != 0 { "native " } else { "" },
            wanted.name(),
        );
        if exact && let Some(respelled) = number.respelled(wanted) {
            message.push_str(", or just write the value as ");
            message.push_str(&respelled);
        }
        message.push('.');
        let at = self.place_in_statement(varname);
        self.found = Some(ScopeDiagnostic::LiteralType(Box::new(MistypedLiteral {
            varname: varname.to_string(),
            vartype: conversion,
            native: wanted.native(),
            suggestiontype,
            value: literal.clone(),
            message: crate::word_wrap::naive_word_wrap(&message, 72),
            line: self.line_of(at),
            at,
        })));
    }

    /// Judges the initializer of the variable `stmt` declares, and records
    /// its type for the assignments that follow.
    // Cost: O(|name| + d + p), d = lexical scope depth, p = nesting of the
    // package.
    pub(super) fn check_declared_literal(&mut self, stmt: &Stmt) {
        let Stmt::VarDecl {
            name,
            expr,
            type_constraint: Some(constraint),
            where_constraint: None,
            constant: None,
            marks,
            ..
        } = stmt
        else {
            return;
        };
        // A group's and a sigilless variable's values are checked when bound.
        if marks.signature_element || marks.sigilless_decl || marks.pointy_param {
            return;
        }
        // `my Int:D $x` is not judged for its initializer.
        let plain = crate::type_smiley::strip_type_smiley(constraint);
        let Some(wanted) = self.numeric_type(plain) else {
            return;
        };
        let varname = match name.starts_with(['@', '%', '&']) {
            true => name.clone(),
            false => format!("${name}"),
        };
        if plain == constraint {
            self.check_literal(&varname, wanted, "", expr);
        }
        if varname.starts_with('$')
            && let Some(scope) = self.scopes.last_mut()
        {
            let smiley = match &constraint[plain.len()..] {
                ":D" => ":D",
                ":U" => ":U",
                _ => "",
            };
            scope.numeric_types.insert(varname, (wanted, smiley));
        }
    }

    /// Judges `name = expr`.
    // Cost: O(d + |name|), d = lexical scope depth.
    pub(super) fn check_assigned_literal(&mut self, name: &str, expr: &Expr) {
        if self.found.is_some() || Number::written(expr).is_none() {
            return;
        }
        let varname = format!("${name}");
        let declaring = self
            .scopes
            .iter()
            .rev()
            .find(|scope| scope.symbols.contains_key(varname.as_str()));
        if let Some((wanted, smiley)) =
            declaring.and_then(|scope| scope.numeric_types.get(&varname))
        {
            self.check_literal(&varname, *wanted, smiley, expr);
        }
    }

    /// Judges the initializer of the attribute `stmt` declares. The argument
    /// of `is default(EXPR)`, which also stands in for an initializer that was
    /// not written, is judged with the attribute instead
    /// (`X::TypeCheck::Attribute::Default`).
    // Cost: O(d + p), d = lexical scope depth, p = nesting of the package.
    pub(super) fn check_attribute_literal(&mut self, stmt: &Stmt) {
        if let Stmt::HasDecl {
            name,
            is_public,
            sigil,
            type_constraint: Some(constraint),
            type_smiley: None,
            where_constraint: None,
            default: Some(default),
            is_default: None,
            ..
        } = stmt
            && let Some(wanted) = self.numeric_type(constraint)
        {
            let twigil = if *is_public { '.' } else { '!' };
            self.check_literal(&format!("{sigil}{twigil}{name}"), wanted, "", default);
        }
    }
}
