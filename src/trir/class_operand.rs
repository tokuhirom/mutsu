//! A bareword term in a TRIR routine that names a type object
//! (`nqp::getattr($o, IB, '$!a')`, `nqp::create(IB)`).
//!
//! rakudo resolves that name at compile time. mutsu resolves a bareword at
//! run time, through the whole term-resolution chain, on every execution —
//! ~4,700 instructions, more than half of what such a site cost. A name that
//! resolved to a type object keeps resolving to it until a declaration
//! changes, so the site remembers the answer for one registry write
//! generation.
//!
//! Which answers may be remembered depends on whether the value is used:
//!
//! - The class operand of an attribute op is only owed for its *effect*
//!   (resolving at all, failing when it names nothing): the attribute ops
//!   ignore its value, because an instance has one attribute store, not one
//!   per class. Any type object it resolved to is remembered.
//! - Everywhere else the value is used, so only a type object named by the
//!   bareword's own spelling is remembered. That is the answer of the
//!   type-name branch of the resolution chain, which reads nothing but the
//!   registry, and only while `env` binds nothing else under the name: a
//!   type capture bound to the same-named class answers the spelling too,
//!   and rebinds without a registry write. A name that answered through a
//!   binding (a sigilless `\T` bound to `Int`, an imported routine, a nested
//!   class's qualified name) is re-resolved on every execution, as before.

pub(crate) use crate::opcode_sites::{ClassOperandScope, ClassOperandSite};

impl crate::runtime::Interpreter {
    /// Execute a [`ClassOperandSite`]: the bareword's value, from the site's
    /// memo when the registry has not been written since it was resolved.
    // Cost: O(1) on a hit; a miss costs one bareword resolution.
    pub(crate) fn trir_class_operand(
        &mut self,
        site: &ClassOperandSite,
        compiled_fns: &crate::opcode::CompiledFns,
    ) -> Result<crate::value::Value, crate::value::RuntimeError> {
        use crate::value::{Value, ValueView};
        let generation = self.types.registry_write_generation();
        if let Some(sym) = site.cached(generation)
            && self.class_operand_unbound(site)
        {
            return Ok(Value::package(sym));
        }
        let v = self.resolve_class_operand(site, compiled_fns)?;
        if let ValueView::Package(sym) = v.view()
            && site.rememberable(sym)
            && self.class_operand_unbound(site)
        {
            site.remember(generation, sym);
        }
        Ok(v)
    }

    /// Resolve `site`'s name from the scope it is read in
    /// ([`ClassOperandScope`]).
    ///
    /// A TRIR routine runs over its caller's `env` frame, whose own terms
    /// (`constant K`) the resolution would take for the routine's. So the
    /// name is looked up from an empty frame of the routine's own, linked to
    /// the unit when the routine is declared at its top level, as a bytecode
    /// body's frame is. A name no `env` ever bound as a term needs none.
    // Cost: one bareword resolution, plus O(1) for the frame.
    fn resolve_class_operand(
        &mut self,
        site: &ClassOperandSite,
        compiled_fns: &crate::opcode::CompiledFns,
    ) -> Result<crate::value::Value, crate::value::RuntimeError> {
        if let Some(written) = site.written
            && let Some(meant) = self.value_of_written_name(site.name, written.as_str())
        {
            return Ok(meant);
        }
        let caller = (site.scope != ClassOperandScope::Frame
            && crate::symbol::maybe_env_key(site.term_key))
        .then(|| {
            let frame = crate::env::Env::scoped_child(self.env().clone());
            let caller = std::mem::replace(self.env_mut(), frame);
            if site.scope == ClassOperandScope::UnitRoutine {
                self.env_mut().mark_outer_is_unit();
            }
            caller
        });
        let foreign_unit = site.scope != ClassOperandScope::Frame
            && self.module.unit_is_settled_loaded_module(self.current_unit);
        let resolved = self.push_bare_word_value_in(site.name, compiled_fns, false, foreign_unit);
        if let Some(caller) = caller {
            *self.env_mut() = caller;
        }
        resolved?;
        Ok(self.stack.pop().unwrap_or(crate::value::Value::NIL))
    }

    /// Whether a remembered answer may stand for `site` right now. A term's
    /// value is used, and a type capture (`sub f(::T $x) { nqp::create(T) }`)
    /// or a role's type parameter rebinds the name in `env` without writing
    /// the registry, so a term is only remembered, and its memo only used,
    /// while `env` leaves the name to its type object
    /// ([`Self::env_leaves_type_name_as`]). An attribute op's operand
    /// is owed only for its effect, which such a binding does not change.
    // Cost: O(1), one `env` probe for a term.
    pub(crate) fn class_operand_unbound(&self, site: &ClassOperandSite) -> bool {
        site.effect_only || self.env_leaves_type_name_keyed(site.name, site.name, site.term_key)
    }
}
