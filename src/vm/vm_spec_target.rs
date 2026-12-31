//! What the specializing tier compiles and runs a body for (ADR-23196 D1).
//!
//! The body compiler and the executor read a routine's slot layout, its
//! parameters, its return spec and its package through a [`SpecTarget`], so
//! one op list, one executor and one native lowering serve every routine
//! kind. A method call plan provides one with a receiver; a sub provides one
//! without (`vm_spec_sub`), and the ops that read or write a receiver do not
//! compile for it.

use crate::runtime::MethodDef;
use crate::symbol::Symbol;

/// The routine a body is compiled for.
#[derive(Clone, Copy)]
pub(super) struct SpecTarget<'a> {
    /// The routine's signature, return spec and nested routines.
    pub(super) def: &'a MethodDef,
    /// The class that declares a method, the package of a sub.
    pub(super) owner: Symbol,
    /// The routine has an invocant.
    pub(super) receiver: bool,
    /// The code is a closure's: it reads captured variables by index, and
    /// its arguments reach the body bound.
    pub(super) closure: bool,
}

impl<'a> SpecTarget<'a> {
    /// The target of a method call through `plan`.
    // Cost: O(1).
    pub(super) fn method(plan: &'a super::vm_method_call_plan::MethodCallPlan) -> Self {
        Self {
            def: plan.def.as_ref(),
            owner: plan.owner,
            receiver: true,
            closure: false,
        }
    }

    /// Whether the routine is a method, whose captured variables are read
    /// from its definition (`vm_spec_captures`).
    // Cost: O(1).
    #[inline]
    pub(super) fn is_method(&self) -> bool {
        self.receiver && !self.closure
    }
}
