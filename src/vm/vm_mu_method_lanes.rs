//! The lanes both method-call opcodes try for `Mu` methods and metamethods.

use super::vm_call_method_ops::MethodName;
use super::*;

impl Interpreter {
    /// The call's result when one of the `Mu` or `.^` lanes takes it; the
    /// receiver and the arguments are then off the stack.
    // Cost: O(1) to refuse, else that of the lane.
    pub(super) fn try_mu_method_lanes(
        &mut self,
        code: &CompiledCode,
        name: MethodName<'_>,
        arity: u32,
        modifier_idx: Option<u32>,
        quoted: bool,
        arg_sources_idx: Option<u32>,
    ) -> Option<Result<Value, RuntimeError>> {
        // A reading metamethod of a plain `Attribute` (`vm_attribute_meta_lane`).
        if let Some(result) = self.try_attribute_meta_lane(
            code,
            name.raw,
            name.sym,
            arity,
            modifier_idx.is_none() && !quoted,
            arg_sources_idx,
        ) {
            return Some(result);
        }
        // `$type.HOW.archetypes.nominalizable` (`vm_archetypes_lane`).
        if let Some(result) =
            self.try_archetypes_lane(name.sym, arity, modifier_idx.is_none() && !quoted)
        {
            return Some(result);
        }
        // `Hash.new`, `$v.WHAT.new` of a core collection (`vm_empty_collection_lane`).
        if let Some(result) = self.try_empty_collection_lane(name.sym, arity, modifier_idx, quoted)
        {
            return Some(result);
        }
        // `Mu.clone` on a user-class instance (`vm_clone_lane`).
        if let Some(result) = self.try_clone_call_lane(name.sym, arity, modifier_idx, quoted) {
            return Some(result);
        }
        // `Mu.take` on a user-class instance (`vm_take_method_lane`).
        if let Some(result) =
            self.try_take_method_lane(name.raw, arity, modifier_idx, quoted, arg_sources_idx)
        {
            return Some(result);
        }
        // `.^name` on an ordinary user class (#17552).
        if let Some(result) =
            self.try_caret_name_lane(code, name.raw, arity, modifier_idx, quoted, arg_sources_idx)
        {
            return Some(result);
        }
        // `.can(NAME)` / `.^can(NAME)` on an ordinary user class or a plain
        // scalar value (`vm_can_lane`).
        if let Some(result) = self.try_can_lane(code, name.raw, arity, modifier_idx, quoted) {
            return Some(result);
        }
        // `.isa(T)` / `.does(T)`, with or without `^` (`vm_type_question_lane`).
        if let Some(result) =
            self.try_type_question_lane(code, name.sym, arity, modifier_idx, quoted)
        {
            return Some(result);
        }
        // `.^m` on a class with a user metaclass that declares `m`.
        if let Some(result) = self.try_custom_how_caret_lane(
            code,
            name.raw,
            arity,
            modifier_idx,
            quoted,
            arg_sources_idx,
        ) {
            return Some(result);
        }
        // A name the class answers with its FALLBACK (`vm_fallback_lane`).
        self.try_fallback_lane(name.sym, arity, modifier_idx)
    }
}
