//! The literal named arguments of a method call site that travel out-of-band.
//!
//! `Dog.new(name => "Rex", legs => 4)` used to build one heap `Pair` per named
//! argument (`MakeNamedArg`) and drop it after the call, ~600 instructions an
//! argument, although the default constructor and the binders only read the
//! key and the value. A site whose named argument has a literal key and a
//! value that no `MakeNamedArg` special case touches compiles the VALUE alone
//! and records `(position, key)` in a `NamedArgsSpec`, as `CallFuncNamed`
//! already does for a sub call. The VM builds the Pairs in place at the
//! site's entry unless a lane consumes the values by key first
//! (`vm_method_named_args`), so every other reader still sees the Pair the
//! eager op would have built.

use super::Compiler;
use crate::ast::Expr;
use crate::token_kind::TokenKind;
use crate::value::ValueView;

impl Compiler {
    /// The key and value expression of `arg` when it is a named argument
    /// whose Pair the method call site may build itself: a literal `Str` key
    /// (`key => v`, `:key(v)`) and a value whose `MakeNamedArg` would be the
    /// plain `key => value` one -- a literal, an infix expression (other
    /// than a nested `=>`) or a string interpolation. A variable value keeps
    /// the in-band op: its Pair captures the variable's container (eagerly,
    /// or lazily at the site, #19384), and so do the element, declaration and
    /// sigilless-term shapes. A lexical `&infix:<=>>` keeps it too.
    // Cost: O(1), plus O(o) for the lexical-operator check, o = lexical infix
    // operators in scope.
    pub(super) fn out_of_band_method_named_arg<'a>(
        &self,
        arg: &'a Expr,
    ) -> Option<(String, &'a Expr)> {
        let Expr::Binary {
            op: TokenKind::FatArrow,
            left,
            right,
            ..
        } = Self::peel_assign_parens(arg)
        else {
            return None;
        };
        let Expr::Literal(key) = left.as_ref() else {
            return None;
        };
        let ValueView::Str(key) = key.view() else {
            return None;
        };
        let plain_value = match right.as_ref() {
            Expr::Literal(_) | Expr::StringInterpolation(_) => true,
            Expr::Binary { op, .. } => !matches!(op, TokenKind::FatArrow),
            _ => false,
        };
        if !plain_value
            || (!self.lexical_infix_ops.is_empty()
                && self.lexical_infix_callable(&TokenKind::FatArrow).is_some())
        {
            return None;
        }
        Some((key.to_string(), right.as_ref()))
    }
}
