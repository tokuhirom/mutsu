//! The light call paths' check for a `UInt` constraint
//! ([`crate::opcode::FastParamType::UInt`], #10110), and for the `Numeric` /
//! `Real` roles, which are checked the same way: inline for a built-in
//! number, by the type matcher for every other shape.
//!
//! `UInt` is core's `subset UInt of Int where { not .DEFINITE or $_ >= 0 }`.
//! For the values it is almost always given -- a plain `Int`, a big integer or
//! a `Bool` -- the answer is a sign test. Every other shape (a type object, an
//! allomorph, an enum value, an `Int` subclass) goes to the full type matcher,
//! so a light call answers exactly what the general binder answers.

use super::*;

impl Interpreter {
    /// The `UInt` answer for a value whose shape alone decides it, or `None`.
    // Cost: O(1).
    #[inline]
    pub(super) fn uint_inline_answer(val: &Value) -> Option<bool> {
        match val.view() {
            ValueView::Int(i) => Some(i >= 0),
            ValueView::BigInt(b) => Some(b.sign() != num_bigint::Sign::Minus),
            // `False` is 0 and `True` is 1: both are non-negative `Int`s.
            ValueView::Bool(_) => Some(true),
            _ => None,
        }
    }

    /// The `Numeric` (or, with `real`, `Real`) answer for a value whose shape
    /// alone decides it, or `None`: a built-in number is one, a string or a
    /// list is not, and a type object, an allomorph, an enum value or an
    /// object is left to the type matcher.
    // Cost: O(1).
    #[inline]
    pub(super) fn numeric_inline_answer(val: &Value, real: bool) -> Option<bool> {
        match val.view() {
            ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Bool(_)
            | ValueView::Rat(..)
            | ValueView::FatRat(..)
            | ValueView::BigRat(..) => Some(true),
            ValueView::Complex(..) => Some(!real),
            ValueView::Str(_) | ValueView::Array(..) | ValueView::Hash(_) | ValueView::Nil => {
                Some(false)
            }
            _ => None,
        }
    }

    /// The inline answer of an interpreter-assisted kind
    /// ([`crate::opcode::FastParamType::interp_assisted`]), or `None` when
    /// only the type matcher can decide `val`.
    // Cost: O(1).
    #[inline]
    pub(super) fn assisted_inline_answer(
        val: &Value,
        kind: crate::opcode::FastParamType,
    ) -> Option<bool> {
        use crate::opcode::FastParamType as T;
        match kind {
            T::UInt => Self::uint_inline_answer(val),
            T::Numeric => Self::numeric_inline_answer(val, false),
            T::Real => Self::numeric_inline_answer(val, true),
            _ => None,
        }
    }

    /// Does `val` satisfy an interpreter-assisted constraint (`UInt`,
    /// `Numeric`, `Real`)? The shape decides when it can; the type matcher
    /// otherwise, so the answer is always the general binder's.
    // Cost: O(1) for a built-in number; otherwise O(m) in
    // `type_matches_value`, m = the value's type MRO.
    pub(crate) fn light_assisted_check(
        &mut self,
        val: &Value,
        kind: crate::opcode::FastParamType,
        name_sym: Symbol,
    ) -> bool {
        let val = val.descalarize();
        match Self::assisted_inline_answer(val, kind) {
            Some(answer) => answer,
            None => self.type_matches_value(name_sym.as_str(), val),
        }
    }

    /// [`Self::fast_type_check_tagged`] for a bind site that has the
    /// interpreter at hand, so a `UInt`/`Numeric`/`Real` shape the tagged form
    /// cannot decide inline is decided by the type matcher instead of being
    /// refused.
    // Cost: O(1), or `light_assisted_check`'s for an assisted constraint.
    #[inline]
    pub(crate) fn light_param_type_check(
        &mut self,
        val: &Value,
        kind: crate::opcode::FastParamType,
        name_sym: Symbol,
    ) -> bool {
        if kind.interp_assisted() {
            self.light_assisted_check(val, kind, name_sym)
        } else {
            Self::fast_type_check_tagged(val, kind, name_sym)
                || self.light_instance_of_builtin(val, name_sym.as_str())
        }
    }

    /// An object of a user class that inherits a builtin
    /// (`class TextString { also is Str }`) is no builtin value shape, so the
    /// shape-based fast checks refuse it; its MRO decides.
    // Cost: O(m) in `type_matches_value`, m = the value's type MRO; O(1) for any
    // other shape.
    fn light_instance_of_builtin(&mut self, val: &Value, type_name: &str) -> bool {
        matches!(val.view(), ValueView::Instance { .. }) && self.type_matches_value(type_name, val)
    }

    /// [`Self::light_return_type_check_tagged`] for the light return check:
    /// `Nil` and a `Failure` pass any return type, and a `UInt` return is
    /// checked like a `UInt` parameter (and a `Numeric`/`Real` one likewise).
    // Cost: O(1), or `light_assisted_check`'s for an assisted return type.
    #[inline]
    pub(super) fn light_return_check(
        &mut self,
        val: &Value,
        kind: crate::opcode::FastParamType,
        name_sym: Symbol,
    ) -> bool {
        if !kind.interp_assisted() {
            return Self::light_return_type_check_tagged(val, kind, name_sym);
        }
        if val.is_nil() {
            return true;
        }
        if let ValueView::Instance { class_name, .. } = val.view()
            && crate::value::failure_class::is_failure_class(class_name)
        {
            return true;
        }
        self.light_assisted_check(val, kind, name_sym)
    }

    /// [`Self::fast_type_check`] for a by-name bind site with the interpreter
    /// at hand; see [`Self::light_param_type_check`].
    // Cost: O(1), or `light_assisted_check`'s for an assisted constraint.
    pub(super) fn light_type_check_by_name(&mut self, val: &Value, type_name: &str) -> bool {
        // A `:D`/`:U` constraint (`is_fast_type_name` admits one on a boxed
        // concrete base): the base, then the smiley.
        if let (base, Some(smiley)) = crate::opcode::TypeSmiley::split(type_name) {
            return self.light_type_check_by_name(val, base)
                && Self::light_param_smiley_admits(val, smiley);
        }
        if let Some(kind) = crate::opcode::FastParamType::of(type_name)
            && kind.interp_assisted()
        {
            self.light_assisted_check(val, kind, Symbol::intern(type_name))
        } else {
            Self::fast_type_check(val, type_name) || self.light_instance_of_builtin(val, type_name)
        }
    }

    /// The binding error a light bind raises for an argument that failed
    /// parameter `pd`'s constraint `tc`: the general binder's
    /// `X::TypeCheck::Binding::Parameter`, worded as a *constraint* failure
    /// when an `Int` failed `UInt`'s `where` (rakudo: "Constraint type check
    /// failed in binding to parameter '$x'; expected UInt but got Int (-1)").
    // Cost: O(m) in `type_matches_value`, m = the value's type MRO.
    pub(super) fn light_param_type_failure(
        &mut self,
        pd: &crate::ast::ParamDef,
        tc: &str,
        val: &Value,
        routine: &str,
    ) -> RuntimeError {
        // A `:D`/`:U` parameter: a value of the base type failed only the
        // smiley, which is the binder's concreteness error; any other value
        // fails the base, named without its smiley (`expected Str`).
        let tc = match crate::opcode::TypeSmiley::split(tc) {
            (base, Some(smiley)) => {
                if self.type_matches_value(base, val) {
                    let got = match val.view() {
                        ValueView::Package(pkg) => pkg.resolve().to_string(),
                        _ => crate::runtime::value_type_name(val).to_string(),
                    };
                    return RuntimeError::parameter_invalid_concreteness(
                        base,
                        &got,
                        crate::qualified::last_segment(Symbol::intern(routine)).as_str(),
                        &pd.name,
                        smiley == crate::opcode::TypeSmiley::Definite,
                        pd.is_invocant,
                    );
                }
                base
            }
            (tc, None) => tc,
        };
        if tc == "UInt" && self.type_matches_value("Int", val) {
            return self.subset_constraint_binding_error(pd, &pd.name, tc, tc, val);
        }
        // A subset this unit declared under a core name (#19031): a value
        // of its refinee that the `where` rejected is a constraint failure.
        if self.core_name_subset_applies(tc) {
            let refinee = self.registry().subsets.get(tc).map(|def| def.base.clone());
            if let Some(refinee) = refinee
                && self.type_matches_value(&refinee, val)
            {
                return self.subset_constraint_binding_error(pd, &pd.name, tc, tc, val);
            }
        }
        self.typecheck_binding_parameter_failure(
            &crate::runtime::types::param_display_name(pd),
            tc,
            val,
        )
        .with_parameter_object(pd, Some(&*self))
    }
}
