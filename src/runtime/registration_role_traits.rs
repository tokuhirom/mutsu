//! A role trait runs against the candidate under construction (#23411).

use super::registration_role_decl::RoleDeclCx;
use super::*;
use crate::opcode::DeclTraitArg;

impl Interpreter {

    // Cost: the argument evaluation and trait dispatch.
    pub(super) fn run_role_is_trait(
        &mut self,
        cx: &RoleDeclCx<'_>,
        (name, arg): &(String, Option<DeclTraitArg>),
    ) -> Result<(), RuntimeError> {
        if super::array_type_trait::is_array_type_trait(name)
            || name == super::implementation_detail_types::TRAIT_NAME
        {
            return Ok(());
        }
        let value = match arg {
            Some(arg) => self.eval_decl_trait_arg(arg)?,
            None => Value::TRUE,
        };
        self.dispatch_role_is_trait(cx, name, Value::pair(name.clone(), value))
    }

    // Cost: O(m + a) for the current methods and attributes, plus the handler.
    pub(super) fn dispatch_role_is_trait(
        &mut self,
        cx: &RoleDeclCx<'_>,
        name: &str,
        arg: Value,
    ) -> Result<(), RuntimeError> {
        let candidate = super::types::role_candidate_type_name(cx.name, cx.role_def.role_id);
        let target = Value::package(crate::symbol::Symbol::intern(&candidate));
        self.types.registry_mut().roles_in_trait_dispatch.push((
            cx.name.to_string(),
            std::sync::Arc::new(cx.role_def.clone()),
        ));
        let result = self.vm_call_trait_mod_is(vec![target, arg]);
        self.types.registry_mut().roles_in_trait_dispatch.pop();
        match result {
            Err(err) if Self::is_trait_mod_no_candidate(&err) => {
                Err(self.types.unknown_parent_error(cx.name, name))
            }
            other => other.map(|_| ()),
        }
    }
}
